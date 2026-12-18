#lang racket

;;; rebuild/magicsh/ui/repl-surface.rkt
;;;
;;; Default pure REPL surface built from display-profile: prompt/theme/keymap/
;;; input modes/panels/commands, with no terminal IO or process/signal logic.

(require racket/list
         racket/string
         (only-in tui/base-char/screen/width char-width)
         (only-in tui mods-ctrl? mods-alt?)
         "../env/config.rkt"
         "../env/default.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "../env/snapshot.rkt"
         "../syntax/parser.rkt"
         "../syntax/ast.rkt"
         "../editor/command.rkt"
         "../editor/keymap.rkt"
         "display-profile.rkt"
         "display-command.rkt"
         "input-mode.rkt"
         "theme.rkt"
         "prompt.rkt"
         "surface.rkt"
         "display-event.rkt"
         "display-effect.rkt"
         "panels.rkt"
         "styled.rkt"
         "geometry.rkt"
         "viewport.rkt"
         "panel.rkt"
         "workspace.rkt")

(provide
 (struct-out repl-surface-state)
 initial-repl-state
 make-repl-surface
 default-repl-surface
 repl-surface-update
 repl-surface-render
 repl-surface-layout
 sexp-balanced?
 repl-keymap)

(struct repl-surface-state
  (rows cols mode locked? input cursor notice-lines
   show-help? config-diff running? meta)
  #:transparent)

(define (initial-repl-state
         #:rows [rows 24]
         #:cols [cols 80]
         #:mode [mode 'shell]
         #:locked? [locked? #f]
         #:input [input ""]
         #:cursor [cursor 0]
         #:notice-lines [notice-lines '()]
         #:show-help? [show-help? #f]
         #:config-diff [config-diff #f]
         #:running? [running? #f]
         #:meta [meta (hash)])
  (repl-surface-state rows cols mode locked? input
                      (max 0 (min cursor (string-length input)))
                      notice-lines show-help? config-diff running? meta))

(define (make-repl-surface #:state [state (initial-repl-state)])
  (make-surface state
                repl-surface-update
                repl-surface-render
                repl-surface-layout))


;; ── keymap / command dispatch ─────────────────────────────────────────

(define (repl-keymap profile)
  (define layers (display-profile-keymap profile))
  (make-layered-keymap
   (for/hash ([(layer km) (in-hash layers)])
     (values layer (if (keymap? km) km (make-keymap))))))

(define (keymap-command-name profile mode key mods)
  (define lkm (repl-keymap profile))
  (define cmd (keymap-lookup lkm key mods (list mode 'editor 'global)))
  (and (command? cmd) (command-name cmd)))

(define (state-with state #:input [input (repl-surface-state-input state)]
                           #:cursor [cursor (repl-surface-state-cursor state)]
                           #:mode [mode (repl-surface-state-mode state)]
                           #:locked? [locked? (repl-surface-state-locked? state)]
                           #:notice-lines [notice-lines (repl-surface-state-notice-lines state)]
                           #:show-help? [show-help? (repl-surface-state-show-help? state)]
                           #:config-diff [config-diff (repl-surface-state-config-diff state)]
                           #:running? [running? (repl-surface-state-running? state)]
                           #:rows [rows (repl-surface-state-rows state)]
                           #:cols [cols (repl-surface-state-cols state)])
  (repl-surface-state rows cols mode locked? input
                      (max 0 (min cursor (string-length input)))
                      notice-lines show-help? config-diff running?
                      (repl-surface-state-meta state)))

(define (reset-input state [mode (repl-surface-state-mode state)]
                            [locked? (repl-surface-state-locked? state)])
  (state-with state #:input "" #:cursor 0 #:mode mode #:locked? locked?))

(define (insert-text state text)
  (define input (repl-surface-state-input state))
  (define cur (repl-surface-state-cursor state))
  (define new-input
    (string-append (substring input 0 cur) text (substring input cur)))
  (state-with state #:input new-input #:cursor (+ cur (string-length text))))

(define (backspace state)
  (define input (repl-surface-state-input state))
  (define cur (repl-surface-state-cursor state))
  (if (<= cur 0)
      state
      (state-with state
                  #:input (string-append (substring input 0 (sub1 cur))
                                         (substring input cur))
                  #:cursor (sub1 cur))))

(define (move-cursor state delta)
  (define n (string-length (repl-surface-state-input state)))
  (state-with state #:cursor (max 0 (min n (+ (repl-surface-state-cursor state) delta)))))

(define (sexp-balanced? text)
  (define n (string-length text))
  (let loop ([i 0] [stack '()] [mode 'normal])
    (define ch (if (< i n) (string-ref text i) #f))
    (cond
      [(>= i n) (null? stack)]
      [(eq? mode 'line-comment)
       (loop (add1 i) stack (if (char=? ch #\newline) 'normal 'line-comment))]
      [(eq? mode 'string)
       (cond
         [(char=? ch #\\) (loop (min n (+ i 2)) stack 'string)]
         [(char=? ch #\") (loop (add1 i) stack 'normal)]
         [else (loop (add1 i) stack 'string)])]
      [else
       (cond
         [(char=? ch #\;) (loop (add1 i) stack 'line-comment)]
         [(char=? ch #\") (loop (add1 i) stack 'string)]
         [(memv ch '(#\( #\[ #\{))
          (loop (add1 i) (cons ch stack) 'normal)]
         [(memv ch '(#\) #\] #\}))
          (define expected
            (case ch [(#\)) #\(] [(#\]) #\[] [(#\}) #\{]))
          (if (and (pair? stack) (char=? (car stack) expected))
              (loop (add1 i) (cdr stack) 'normal)
              #f)]
         [else (loop (add1 i) stack 'normal)])])))

(define (source-incomplete/shell? source)
  (with-handlers ([shell-incomplete? (λ (e) #t)]
                  [exn? (λ (e) #f)])
    (parse-shell source)
    #f))

(define (colon-notice msg)
  (list (notice-effect (list msg))))

(define (handle-colon-command state input ctx)
  (define-values (name args) (parse-colon-command input))
  (define profile (surface-ctx-profile ctx))
  (case name
    [("env" "diff")
     (define diff (config-env-diff default-config-env
                                   (surface-ctx-config-env ctx)))
     (values (state-with state #:config-diff diff #:show-help? #f) '())]
    [("help")
     (values (state-with state #:show-help? #t #:config-diff #f) '())]
    [("close")
     (values (state-with state #:show-help? #f #:config-diff #f) '())]
    [("clear")
     (values (state-with state #:notice-lines '()) '())]
    [("mode")
     (define which (and (pair? args) (car args)))
     (cond
       [(equal? which "shell")
        (values (state-with state #:mode 'shell #:locked? #f) '())]
       [(equal? which "sexp")
        (values (state-with state #:mode 'sexp #:locked? #t) '())]
       [else (values state (colon-notice "usage: :mode shell|sexp"))])]
    [("theme")
     (define which (and (pair? args) (car args)))
     (define preset (and which (theme-preset (string->symbol which))))
     (cond
       [preset
        (define profile* (struct-copy display-profile profile [theme preset]))
        (values state (list (set-display-profile-effect profile*)))]
       [else
        (values state
                (colon-notice
                 (format "unknown theme: ~a (available: ~a)"
                         (or which "")
                         (string-join
                          (map symbol->string theme-preset-names) " "))))])]
    [("snapshot-save")
     (define path (string-join args " "))
     (if (string=? path "")
         (values state (colon-notice "usage: :snapshot-save FILE"))
         (values state (list (save-config-snapshot-effect path))))]
    [("snapshot-load")
     (define path (string-join args " "))
     (if (string=? path "")
         (values state (colon-notice "usage: :snapshot-load FILE"))
         (values state (list (load-config-snapshot-effect path))))]
    [else
     (values state (colon-notice (format "unknown display command: :~a" name)))]))

(define (submit-state state ctx)
  (define input (repl-surface-state-input state))
  (define trimmed (string-trim input))
  (cond
    [(colon-command? trimmed)
     (define-values (state* fx) (handle-colon-command state trimmed ctx))
     (values (state-with state* #:input "" #:cursor 0) fx)]
    [(string=? trimmed "")
     (values (reset-input state) '())]
    [else
     (define mode (repl-surface-state-mode state))
     (cond
       [(eq? mode 'sexp)
        (if (sexp-balanced? input)
            (values (state-with (reset-input state) #:running? #t)
                    (list (run-sexp-effect input)))
            (values state '()))]
       [else
        (if (source-incomplete/shell? input)
            (values state '())
            (values (state-with (reset-input state) #:running? #t)
                    (list (run-command-effect input mode))))])]))

(define (execute-named-command name state event ctx)
  (define profile (surface-ctx-profile ctx))
  (define override (display-profile-command-ref profile name #f))
  (cond
    [(procedure? override)
     (define-values (state* effects) (override state event ctx))
     (values state* effects)]
    [else
     (case name
       [(submit) (submit-state state ctx)]
       [(cancel) (values (reset-input state) '())]
       [(toggle-mode)
        (if (eq? (repl-surface-state-mode state) 'sexp)
            (values (state-with state #:mode 'shell #:locked? #f) '())
            (values (state-with state #:mode 'sexp #:locked? #t) '()))]
       [(backspace) (values (backspace state) '())]
       [(clear-notices)
        (values (state-with state #:notice-lines '()) '())]
       [(open-help)
        (values (state-with state #:show-help? #t) '())]
       [(close-panel)
        (values (state-with state #:show-help? #f #:config-diff #f) '())]
       [(open-config-diff)
        (define diff (config-env-diff default-config-env
                                      (surface-ctx-config-env ctx)))
        (values (state-with state #:config-diff diff #:show-help? #f) '())]
       [else (values state '())])]))

(define (event-kind-name ev)
  (cond
    [(key-press? ev) 'key-press]
    [(text-input? ev) 'text-input]
    [(resize-event? ev) 'resize]
    [(notice-event? ev) 'notice]
    [(submit-event? ev) 'submit]
    [(cancel-event? ev) 'cancel]
    [(toggle-mode-event? ev) 'toggle-mode]
    [(command-finished-event? ev) 'command-finished]
    [(cursor-result-event? ev) 'cursor-result]
    [(custom-event? ev) (custom-event-name ev)]
    [else 'unknown]))

(define (dispatch-key state ev ctx)
  (define profile (surface-ctx-profile ctx))
  (define key (key-press-key ev))
  (define mods (key-press-mods ev))
  (define mode (repl-surface-state-mode state))
  (define named (or (keymap-command-name profile mode key mods)
                    (and (symbol? key)
                         (case key
                           [(enter return) 'submit]
                           [(escape) 'cancel]
                           [else #f]))))
  (cond
    [named (execute-named-command named state ev ctx)]
    [(and (char? key)
          (not (mods-ctrl? mods))
          (not (mods-alt? mods)))
     (values (insert-text state (string key)) '())]
    [(eq? key 'backspace) (values (backspace state) '())]
    [(eq? key 'del)
     (define input (repl-surface-state-input state))
     (define cur (repl-surface-state-cursor state))
     (if (< cur (string-length input))
         (values (state-with state
                             #:input (string-append (substring input 0 cur)
                                                    (substring input (add1 cur))))
                 '())
         (values state '()))]
    [(eq? key 'left) (values (move-cursor state -1) '())]
    [(eq? key 'right) (values (move-cursor state 1) '())]
    [(eq? key 'home) (values (state-with state #:cursor 0) '())]
    [(eq? key 'end)
     (values (state-with state #:cursor (string-length (repl-surface-state-input state)))
             '())]
    [(eq? key 'tab) (values (insert-text state "  ") '())]
    [else (values state '())]))

(define (repl-surface-update state ev ctx)
  (define-values (state* effects)
    (cond
      [(resize-event? ev)
       (values (state-with state
                           #:rows (resize-event-rows ev)
                           #:cols (resize-event-cols ev))
               '())]
      [(key-press? ev) (dispatch-key state ev ctx)]
      [(text-input? ev)
       (values (insert-text state (text-input-text ev)) '())]
      [(submit-event? ev) (execute-named-command 'submit state ev ctx)]
      [(cancel-event? ev) (execute-named-command 'cancel state ev ctx)]
      [(toggle-mode-event? ev) (execute-named-command 'toggle-mode state ev ctx)]
      [(notice-event? ev)
       (values (state-with state #:notice-lines (notice-event-lines ev)) '())]
      [(command-finished-event? ev)
       (values (state-with state #:running? #f)
               (list (query-cursor-effect)))]
      [(cursor-result-event? ev)
       (values state '())]
      [(custom-event? ev)
       (define name (custom-event-name ev))
       (case name
         [(set-config-diff)
          (values (state-with state #:config-diff (custom-event-payload ev)) '())]
         [(open-help)
          (execute-named-command 'open-help state ev ctx)]
         [(close-panel)
          (execute-named-command 'close-panel state ev ctx)]
         [else (values state '())])]
      [else (values state '())]))
  ;; profile event handler extension point
  (define handler (display-profile-handler-ref (surface-ctx-profile ctx)
                                               (event-kind-name ev)
                                               #f))
  (cond
    [(procedure? handler)
     (define-values (s2 fx2) (handler state* ev ctx))
     (values s2 (append effects fx2))]
    [else (values state* effects)]))

;; ── layout / render ───────────────────────────────────────────────────

(define (repl-surface-layout state size)
  (define rows (surface-size-rows size))
  (define cols (surface-size-cols size))
  (make-workspace rows cols))

(define (prompt-for profile mode ctx)
  (define token (or (display-profile-prompt-ref profile mode #f)
                    (and (eq? mode 'sexp) 'default-sexp-prompt)
                    'default-shell-prompt))
  (define face (resolve-theme-face profile 'prompt))
  (cond
    [(symbol? token)
     (define text
       (case token
         [(default-shell-prompt) "$ "]
         [(default-sexp-prompt) "magicsh(sexp)> "]
         [else "$ "]))
     (styled-line-from-string text face)]
    [else
     (define line (prompt-spec->styled-line token))
     (if (styled-line-faces line)
         line
         (styled-line-fill (styled-line-from-string (styled-line-text line) #f)
                           0 (styled-line-length line) face))]))

(define (build-base-screen state ctx rows cols)
  (define profile (surface-ctx-profile ctx))
  (define prompt (prompt-for profile (repl-surface-state-mode state) ctx))
  (define input (repl-surface-state-input state))
  (define input-face (resolve-theme-face profile 'default))
  (define input-line (styled-line-from-string input input-face))
  (define full-line (styled-line-append prompt input-line))
  (define lines (vector full-line))
  (define vp (make-viewport lines 0 0 0 cols rows 'wrap))
  (define vrows (viewport-vrows vp))
  (define row-runs (project-vrows lines vrows cols))
  (define cursor-char-col (+ (styled-line-length prompt)
                             (repl-surface-state-cursor state)))
  (define-values (cr cc)
    (line-cursor-position (styled-line-text full-line) cols cursor-char-col))
  (define screen-rows
    (for/vector ([r (in-range rows)])
      (if (< r (vector-length row-runs))
          (vector-ref row-runs r)
          '())))
  (define cur-r (min (max 0 cr) (sub1 rows)))
  (define cur-c (max 0 (min cc (sub1 cols))))
  (make-screen cols rows screen-rows
               (list (cursor cur-r cur-c #t))
               '()))

(define (active-panel-specs state ctx)
  (define profile (surface-ctx-profile ctx))
  (define configured (display-profile-panels profile))
  (append
   configured
   (if (repl-surface-state-show-help? state) (list (help-panel-spec)) '())
   (if (pair? (repl-surface-state-notice-lines state))
       (list (notice-panel-spec))
       '())
   (if (repl-surface-state-config-diff state)
       (list (config-diff-panel-spec))
       '())))

(define (repl-surface-render state size ctx)
  (define rows (surface-size-rows size))
  (define cols (surface-size-cols size))
  (define base (build-base-screen state ctx rows cols))
  (define specs (active-panel-specs state ctx))
  (define pctx
    (panel-ctx ctx state cols rows
               (repl-surface-state-notice-lines state)
               (repl-surface-state-config-diff state)))
  (define panels
    (for/list ([spec (in-list specs)])
      (panel-spec-> spec pctx rows cols)))
  (if (null? panels)
      base
      (compose-panels base panels)))

(define default-repl-surface (make-repl-surface))
