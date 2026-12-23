#lang racket

;;; magicsh/exec/inspect.rkt
;;;
;;; Compact, user-friendly printing of env snapshots and the current session.
;;;
;;; Design:
;;;   - top-level header (`env digest=...` / `session digest=...`)
;;;   - section headers indented by two spaces, entries by four spaces
;;;   - no leading glyph/symbol markers
;;;   - type/kind is always present as a text suffix (`[builtin]`,
;;;     `[external]`, `[sh-def]`, ...) so plain output is just as readable as
;;;     colorized output; bright 24-bit colors are an additional cue
;;;   - canonical identity bindings (name -> same-named def) are hidden by
;;;     default to avoid duplicating the shell section; use #:all? #t to show
;;;   - exported variables show their current value when available
;;;   - runtime fields are shown one per line instead of packed together
;;;   - `#:color?` defaults to 'auto (ANSI only on a terminal port)
;;;   - `#:sections`, `#:max-width`, `#:max-entries` allow focused inspection

(require racket/list
         racket/string
         (prefix-in ansi: tui/base/ansi/ansi-format)
         "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/arg-spec.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../syntax/display.rkt"
         "env-ops.rkt"
         "session-hook.rkt")

(provide
 env-print
 print-env
 print-save-env
 env->lines)

;; ── bright, readable color palette ────────────────────────────────────

(define col-header    '(238 242 248))
(define col-digest    '(165 175 190))
(define col-var       '(110 215 235))   ; cyan
(define col-export    '(135 235 155))   ; green
(define col-option    '(255 215 115))   ; yellow
(define col-repl      '(230 160 255))   ; magenta
(define col-shellfn   '(255 165 110))   ; orange
(define col-builtin   '(150 245 185))   ; mint
(define col-external  '(120 180 255))   ; blue
(define col-alias     '(255 150 200))   ; pink
(define col-binding   '(100 220 255))   ; cyan-blue
(define col-meta      '(185 195 212))   ; light gray (not dark)
(define col-del       '(255 118 118))   ; red
(define col-runtime   '(120 220 240))
(define col-inherited '(145 205 230))
(define col-extra     '(245 165 230))
(define col-racket    '(150 235 215))

(define all-section-keys
  '(vars exp opt repl shell bind meta runtime inherited extra racket))

;; ── lines / segments ──────────────────────────────────────────────────

;; A segment is (list text color-or-#f bold?).  A line is a list of segments.
(define (seg text color [bold? #f])
  (list text color bold?))

(define (plain-seg text)
  (seg text #f))

(define (colored text color)
  (list (seg text color)))

(define (pad-right s width)
  (if (>= (string-length s) width)
      s
      (string-append s (make-string (- width (string-length s)) #\space))))

(define (indent-line line depth)
  (if (zero? depth)
      line
      (cons (plain-seg (make-string (* 2 depth) #\space)) line)))

(define (line->string line)
  (apply string-append (map car line)))

(define (line->bytes line color?)
  (if (not color?)
      (string->bytes/utf-8 (line->string line))
      (apply bytes-append
             (for/list ([s (in-list line)])
               (define text (car s))
               (define col (cadr s))
               (define bold? (caddr s))
               (if col
                   (bytes-append
                    (ansi:format-rgb-fg-base (car col) (cadr col) (caddr col))
                    (if bold? ansi:format-bold #"")
                    (string->bytes/utf-8 text)
                    ansi:format-reset)
                   (string->bytes/utf-8 text))))))

;; ── render options ────────────────────────────────────────────────────

(struct render-opts (sections all? max-width max-entries) #:transparent)

(define (normalize-sections sections)
  (cond
    [(or (not sections) (eq? sections 'all)) #f]
    [(symbol? sections)
     (unless (memq sections all-section-keys)
       (error 'env-print "unknown section: ~s" sections))
     (list sections)]
    [(list? sections)
     (for ([s (in-list sections)])
       (unless (and (symbol? s) (memq s all-section-keys))
         (error 'env-print "unknown section: ~s" s)))
     sections]
    [else
     (error 'env-print
            "expected section symbol or list of symbols for #:sections, got: ~s"
            sections)]))

(define (make-render-opts sections all? max-width max-entries)
  (when (and max-width (or (not (exact-nonnegative-integer? max-width))
                           (zero? max-width)))
    (error 'env-print "#:max-width must be #f or a positive integer, got: ~s"
           max-width))
  (when (and max-entries (not (exact-nonnegative-integer? max-entries)))
    (error 'env-print "#:max-entries must be #f or an exact nonnegative integer, got: ~s"
           max-entries))
  (render-opts (normalize-sections sections) all? max-width max-entries))

(define (section-enabled? opts key)
  (define sections (render-opts-sections opts))
  (or (not sections) (and (memq key sections) #t)))

;; ── formatting helpers ────────────────────────────────────────────────

(define (sorted-entries table key->string)
  (sort (hash->list table)
        string<?
        #:key (λ (p) (key->string (car p)))))

(define (key-text k)
  (if (symbol? k) (symbol->string k) (format "~s" k)))

(define (name-text k)
  (if (symbol? k) (symbol->string k) (format "~a" k)))

(define (truncate-text s max-width)
  (cond
    [(not max-width) s]
    [(<= (string-length s) max-width) s]
    [(= max-width 1) "…"]
    [else (string-append (substring s 0 (- max-width 1)) "…")]))

(define (value-string v max-width)
  (define s (format "~s" v))
  (cond
    [(or (not max-width) (<= (string-length s) max-width)) s]
    [(and (string? v) (>= max-width 3))
     ;; Keep the surrounding quotes balanced when truncating a string.
     (define inner (substring s 1 (- (string-length s) 1)))
     (define limit (- max-width 3))
     (format "\"~a…\"" (substring inner 0 (min limit (string-length inner))))]
    [else (truncate-text s max-width)]))

(define (kv-line k v max-width color)
  (colored (format "~a=~a" k (value-string v max-width)) color))

(define (field-line label value color width)
  (colored (format "~a = ~a" (pad-right label width) value) color))

(define (spec-kind-color kind)
  (case kind
    [(sh-def) col-repl]
    [(shell-function) col-shellfn]
    [(builtin) col-builtin]
    [(external) col-external]
    [(alias composition) col-alias]
    [else col-binding]))

;; ── section blocks ────────────────────────────────────────────────────

(define (take-limited lines opts)
  (define max-entries (render-opts-max-entries opts))
  (if (and max-entries (< max-entries (length lines)))
      (take lines max-entries)
      lines))

(define (more-line total shown opts)
  (cond
    [(< shown total)
     (list (indent-line
            (colored (format "… ~a more" (- total shown)) col-digest)
            2))]
    [else '()]))

(define (render-section opts key title color entry-lines counted?)
  (define total (length entry-lines))
  (cond
    [(or (zero? total) (not (section-enabled? opts key))) '()]
    [else
     (define shown-lines (take-limited entry-lines opts))
     (define header (if counted? (format "~a(~a)" title total) title))
     (append
      (list (indent-line (list (seg header color #t)) 1))
      (for/list ([l (in-list shown-lines)])
        (indent-line l 2))
      (more-line total (length shown-lines) opts))]))

(define (counted-section opts key title color entry-lines)
  (render-section opts key title color entry-lines #t))

(define (titled-block opts key title color entry-lines)
  (render-section opts key title color entry-lines #f))

;; ── specs / bindings compact rendering ────────────────────────────────

(define (format-sh-def-body src)
  (define forms (map (λ (f) (format "~s" f)) (sh-def-source-body src)))
  (cond
    [(null? forms) "()"]
    [(null? (cdr forms)) (car forms)]
    [else (string-append "(" (string-join forms "; ") ")")]))

(define (def-entry-line key v max-width)
  (cond
    [(config-tombstone? v)
     (colored (format "~a <removed>" key) col-del)]
    [else
     (define kind (command-spec-kind v))
     (define name (command-spec-name v))
     (define eff (command-spec-env-effect v))
     (define eff-text (if (eq? eff 'none) "" (format " !~a" eff)))
     (define suffix (format "~a [~a]" eff-text kind))
     (define color (spec-kind-color kind))
     (colored
      (case kind
        [(sh-def)
         (define src (command-spec-payload v))
         (format "~a(~a) = ~a~a"
                 key
                 (string-join (map param-decl-display
                                   (sh-def-source-params src))
                              " ")
                 (truncate-text (format-sh-def-body src) max-width)
                 suffix)]
        [(shell-function)
         (format "~a = ~a~a"
                 key
                 (truncate-text
                  (stage-command->display (shell-function-body v))
                  max-width)
                 suffix)]
        [(builtin) (format "~a~a" key suffix)]
        [(external)
         (define program (command-spec-payload v))
         (format "~a~a"
                 (if (string=? program name)
                     key
                     (format "~a = ~s"
                             key
                             (truncate-text program max-width)))
                 suffix)]
        [(alias)
         (format "~a → ~a~a"
                 key
                 (truncate-text (format "~s" (command-spec-payload v)) max-width)
                 suffix)]
        [(composition)
         (format "~a = ~a~a"
                 key
                 (truncate-text (format "~s" (command-spec-payload v)) max-width)
                 suffix)]
        [else
         (format "~a = ~a~a"
                 key
                 (truncate-text (format "~s" (command-spec-payload v)) max-width)
                 suffix)])
      color)]))

(define (shell-function-body spec)
  (shell-function-source-body (command-spec-payload spec)))

(define (binding-entry-line cfg name entry max-width)
  (cond
    [(config-tombstone? entry)
     (colored (format "~s <unbound>" name) col-del)]
    [else
     (define kind (command-ref-kind entry))
     (define target (command-ref-target entry))
     (cond
       [(eq? kind 'def)
        (define spec (config-env-def cfg target))
        (cond
          [spec
           (define k (command-spec-kind spec))
           (colored (format "~s → ~s [~a]"
                            name
                            (name-text target)
                            k)
                    (spec-kind-color k))]
          [else
           (colored (format "~s → ~s [missing]"
                            name
                            (name-text target))
                    col-del)])]
       [(eq? kind 'spec)
        (define k (command-spec-kind target))
        (colored (format "~s → ~s [~a]"
                         name
                         (name-text (command-spec-name target))
                         k)
                 (spec-kind-color k))]
       [else
        (colored (format "~s → ~a [binding]"
                         name
                         (truncate-text (format "~s" entry) max-width))
                 col-binding)])]))

(define (redundant-binding? cfg name entry)
  (and (not (config-tombstone? entry))
       (let ([kind (command-ref-kind entry)]
             [target (command-ref-target entry)])
         (and (eq? kind 'def)
              (symbol? target)
              (string=? name (symbol->string target))
              (config-env-def cfg target)
              #t))))

;; ── snapshot config sections ──────────────────────────────────────────

(define (snapshot-section-lines cfg opts)
  (define maxw (render-opts-max-width opts))
  (define defs (config-env-command-defs cfg))
  (define bindings (config-env-shell-bindings cfg))
  (define vars (config-env-var-table cfg))
  (define exports (config-env-export-table cfg))
  (define options (config-env-option-table cfg))
  (define meta (config-env-metadata cfg))

  (define repl-def-entries
    (for/list ([p (in-list (sorted-entries defs symbol->string))]
               #:when (and (command-spec? (cdr p))
                           (eq? (command-spec-kind (cdr p)) 'sh-def)))
      p))
  (define shell-def-entries
    (for/list ([p (in-list (sorted-entries defs symbol->string))]
               #:when (or (config-tombstone? (cdr p))
                          (and (command-spec? (cdr p))
                               (not (eq? (command-spec-kind (cdr p)) 'sh-def)))))
      p))
  (define binding-entries
    (for/list ([p (in-list (sorted-entries bindings values))]
               #:unless (and (not (render-opts-all? opts))
                             (redundant-binding? cfg (car p) (cdr p))))
      p))

  (define vars-lines
    (for/list ([p (in-list (sorted-entries vars values))])
      (define k (car p))
      (define v (cdr p))
      (if (config-tombstone? v)
          (colored (format "~a <unset>" k) col-del)
          (kv-line k v maxw col-var))))
  (define exports-lines
    (for/list ([p (in-list (sorted-entries exports values))])
      (define k (car p))
      (define v (cdr p))
      (cond
        [(eq? v #t)
         (define raw-var (hash-ref vars k #f))
         (define val-text
           (cond
             [(and raw-var (not (config-tombstone? raw-var)))
              (format "=~a" (value-string raw-var maxw))]
             [else ""]))
         (colored (format "~a~a" k val-text) col-export)]
        [else
         (colored (format "~a <unexported>" k) col-del)])))
  (define options-lines
    (for/list ([p (in-list (sorted-entries options key-text))])
      (define k (car p))
      (define v (cdr p))
      (if (config-tombstone? v)
          (colored (format "~a <unset>" (key-text k)) col-del)
          (kv-line (key-text k) v maxw col-option))))
  (define repl-lines
    (for/list ([p (in-list repl-def-entries)])
      (def-entry-line (car p) (cdr p) maxw)))
  (define shell-lines
    (for/list ([p (in-list shell-def-entries)])
      (def-entry-line (car p) (cdr p) maxw)))
  (define bind-lines
    (for/list ([p (in-list binding-entries)])
      (binding-entry-line cfg (car p) (cdr p) maxw)))
  (define meta-lines
    (for/list ([p (in-list (sorted-entries meta key-text))])
      (kv-line (key-text (car p)) (cdr p) maxw col-meta)))

  (define sections
    (append
     (counted-section opts 'vars "vars" col-var vars-lines)
     (counted-section opts 'exp "exp" col-export exports-lines)
     (counted-section opts 'opt "opt" col-option options-lines)
     (counted-section opts 'repl "repl" col-repl repl-lines)
     (counted-section opts 'shell "shell" col-binding shell-lines)
     (counted-section opts 'bind "bind" col-binding bind-lines)
     (counted-section opts 'meta "meta" col-meta meta-lines)))

  (cond
    [(null? sections)
     (if (render-opts-sections opts)
         '()
         (list (indent-line (colored "(empty)" col-digest) 1)))]
    [else sections]))

;; ── runtime / racket session sections ─────────────────────────────────

(define (runtime-lines rt opts)
  (define maxw (render-opts-max-width opts))
  (define inherited (runtime-env-inherited-env rt))
  (define extra (runtime-env-extra rt))
  (append
   (titled-block
    opts 'runtime "runtime" col-runtime
    (list
     (field-line "cwd" (value-string (runtime-env-cwd rt) maxw)
                 col-runtime 6)
     (field-line "old" (value-string (runtime-env-previous-cwd rt) maxw)
                 col-runtime 6)
     (field-line "status" (format "~a" (runtime-env-status rt))
                 col-runtime 6)
     (field-line "args" (value-string (runtime-env-args rt) maxw)
                 col-runtime 6)
     (field-line "options" (value-string (runtime-env-options rt) maxw)
                 col-runtime 7)))
   (counted-section
    opts 'inherited "inherited" col-inherited
    (for/list ([p (in-list (sorted-entries inherited values))])
      (kv-line (car p) (cdr p) maxw col-inherited)))
   (counted-section
    opts 'extra "extra" col-extra
    (for/list ([p (in-list (sorted-entries extra key-text))])
      (kv-line (key-text (car p)) (cdr p) maxw col-extra)))))

(define (racket-lines rctx opts)
  (define maxw (render-opts-max-width opts))
  (titled-block
   opts 'racket "racket" col-racket
   (list
    (field-line "requires"
                (truncate-text (format "~s" (racket-context-requires rctx)) maxw)
                col-racket 10)
    (field-line "cache"
                (format "~a" (hash-count (racket-context-cache rctx)))
                col-racket 10)
    (field-line "generation"
                (format "~a" (racket-context-generation rctx))
                col-racket 10))))

(define (header-line label digest)
  (list (seg label col-header #t)
        (seg (format " digest=~a"
                     (substring digest 0 (min 12 (string-length digest))))
             col-digest)))

(define (snapshot-lines v opts)
  (define cfg
    (cond
      [(env? v) (env-config v)]
      [(config-env? v) v]
      [else (error 'env-print "expected env or config-env, got: ~s" v)]))
  (append
   (list (header-line "env" (env-digest v)))
   (snapshot-section-lines cfg opts)))

(define (current-session-lines opts)
  (define-values (cfg rt rctx) (call-env-hook))
  (unless (config-env? cfg)
    (error 'env-print "active environment hook did not return a config-env"))
  (unless (runtime-env? rt)
    (error 'env-print "active environment hook did not return a runtime-env"))
  (append
   (list (header-line "session" (env-digest cfg)))
   (snapshot-section-lines cfg opts)
   (runtime-lines rt opts)
   (if (racket-context? rctx)
       (racket-lines rctx opts)
       '())))

(define (lines-for target opts)
  (cond
    [(not target) (current-session-lines opts)]
    [(output-port? target) (current-session-lines opts)]
    [(or (env? target) (config-env? target)) (snapshot-lines target opts)]
    [else
     (error 'env->lines
            "expected env or config-env; got: ~s" target)]))

(define (env->lines [target #f]
                    #:sections [sections #f]
                    #:all? [all? #f]
                    #:max-width [max-width #f]
                    #:max-entries [max-entries #f])
  (define opts (make-render-opts sections all? max-width max-entries))
  (map line->string (lines-for target opts)))

(define (env-print [target #f] [port #f]
                   #:color? [color? 'auto]
                   #:sections [sections #f]
                   #:all? [all? #f]
                   #:max-width [max-width #f]
                   #:max-entries [max-entries #f])
  (define opts (make-render-opts sections all? max-width max-entries))
  (define out
    (cond
      [port
       (unless (output-port? port)
         (error 'env-print "expected output port, got: ~s" port))
       port]
      [(and target (output-port? target)) target]
      [else (current-output-port)]))
  (define effective-target
    (if (and target (output-port? target)) #f target))
  (define lines (lines-for effective-target opts))
  (define use-color?
    (cond
      [(eq? color? #t) #t]
      [(eq? color? #f) #f]
      [(eq? color? 'auto) (terminal-port? out)]
      [else
       (error 'env-print
              "expected #t, #f, or 'auto for #:color?, got: ~s"
              color?)]))
  (for ([line (in-list lines)])
    (write-bytes (line->bytes line use-color?) out)
    (write-bytes #"\n" out))
  (flush-output out)
  (void))

(define print-env env-print)

;; Load a saved env snapshot from PATH and print it with the same canonical
;; env-print layout (one section/entry per line, newline-terminated compact
;; values).  Returning void keeps the convenience API from leaking an env
;; struct into top-level REPL output.  With no path (or #f/"") print the
;; current session environment instead.
(define (print-save-env [path #f] [port #f]
                        #:color? [color? 'auto]
                        #:sections [sections #f]
                        #:all? [all? #f]
                        #:max-width [max-width #f]
                        #:max-entries [max-entries #f])
  (define target
    (cond
      [(or (not path)
           (and (string? path) (string=? path "")))
       #f]
      [(or (string? path) (path? path))
       (env-load path)]
      [else
       (error 'print-save-env
              "expected snapshot file path, got: ~s"
              path)]))
  (env-print target port
             #:color? color?
             #:sections sections
             #:all? all?
             #:max-width max-width
             #:max-entries max-entries))
