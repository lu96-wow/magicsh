#lang racket

;;; rebuild/magicsh/racket/completion.rkt - Racket syntax completion (pure)
;;;
;;; Ported from edit-tui/lang/racket/completion/completion.rkt, simplified for
;;; the magicsh REPL: the input buffer is the source text, session namespace
;;; symbols are supplied as a seed pool, and module exports / module index use
;;; an explicit cache owned by racket-context (never hidden module state).
;;;
;;; Candidate sources:
;;;   * session namespace symbols (racket/base + required modules + defines)
;;;   * current input local definitions / bindings / symbols
;;;   * current input require specs (incl. only-in / prefix-in / rename-in)
;;;   * static magicsh s-exp API names
;;;   * Racket keyword categories
;;;   * require / #lang module path completion (installed modules + local files)

(require racket/file
         racket/list
         racket/path
         racket/string
         setup/dirs
         "../editor/highlight/racket-keywords.rkt"
         "source.rkt"
         "analysis.rkt"
         "lex.rkt"
         "pool.rkt"
         "module-index.rkt")

(provide
 racket-completion-candidates
 racket-completion-prefix
 racket-namespace-completion-names
 racket-api-names
 racket-module-path-context?)

;; Static magicsh s-expression API names (available even before the session
;; namespace has the API attached).
(define racket-api-names
  '("define-sh" "bind-shell-command" "unbind-shell-command"
    "sh-cmd" "sh-cmd*" "sh-seq" "sh-and" "sh-or" "sh-not"
    "sh-subshell" "sh-group" "sh-pipe" "sh-run" "sh-run/string"
    "shell-parse" "shell-parse-ast" "comp-display"
    "env" "env?" "env-digest" "env=?" "env-empty" "env-default"
    "env-current" "current-env" "env-use" "env-ref"
    "env-ref-vars" "env-ref-sexp-func" "env-ref-shell-func" "env-ref-shell"
    "env-add" "env-merge" "env-overlay" "env-sub"
    "env-load" "load-env" "env-save" "save-env"
    "env-set-var" "env-unset-var" "env-set-exported"
    "env-set-exported-var" "env-unexport"
    "env-define-sh" "env-set-def" "env-remove-def"
    "env-bind-shell-command" "env-bind" "env-unbind-shell-command"
    "env-set-option" "env-unset-option" "env-set-meta"
    "env-print" "print-env" "env->lines"
    "command-ref?" "command-spec?" "config-env?" "runtime-env?"))

(define (internal-namespace-symbol? s)
  (or (string=? s "")
      (string-prefix? s "#")))

;; Namespace bindings -> completion names.  Called on each refresh (cheap:
;; ~0.5ms for a racket/base namespace) so newly defined top-level names are
;; visible immediately without a hidden cache.
(define (racket-namespace-completion-names ns)
  (for/list ([sym (in-list (namespace-mapped-symbols ns))]
             #:unless (internal-namespace-symbol? (symbol->string sym)))
    (symbol->string sym)))

;; ── prefix / filter / rank ────────────────────────────────────────────

(define (racket-completion-prefix text line col)
  (define lines (string-split text "\n" #:trim? #f))
  (define line-text
    (if (and (exact-nonnegative-integer? line) (< line (length lines)))
        (list-ref lines line)
        ""))
  (define n (min (max 0 col) (string-length line-text)))
  (define separators
    '(#\( #\) #\[ #\] #\{ #\} #\" #\; #\' #\` #\,))
  (define start
    (let loop ([i n])
      (cond
        [(zero? i) 0]
        [else
         (define ch (string-ref line-text (sub1 i)))
         (if (or (char-whitespace? ch) (memv ch separators))
             i
             (loop (sub1 i)))])))
  (substring line-text start n))

(define (string-prefix-of? s prefix)
  (and (>= (string-length s) (string-length prefix))
       (string=? prefix (substring s 0 (string-length prefix)))))

(define (completion-filter pool prefix)
  (remove-duplicates
   (for/list ([x (in-list pool)]
              #:when (and (string? x)
                          (string-prefix-of? x prefix)))
     x)
   equal?))

(define (completion-rank cands)
  (sort cands
        (λ (a b)
          (cond
            [(< (string-length a) (string-length b)) #t]
            [(> (string-length a) (string-length b)) #f]
            [else (string<? a b)]))))

;; Exact prefix first, then shorter first (edit-tui semantics).  Keeping the
;; exact match first also makes completion-driven docs follow the full word
;; the user typed when it is itself a candidate.
(define (exact-prefix-first cands prefix)
  (define (exact? x) (string=? x prefix))
  (append (filter exact? cands)
          (filter (λ (x) (not (exact? x))) cands)))

(define (completion-choose pool prefix)
  (exact-prefix-first (completion-rank (completion-filter pool prefix))
                      prefix))

(define (cache-get cache key make)
  (if (not cache)
      (make)
      (if (hash-has-key? cache key)
          (hash-ref cache key)
          (let ([v (make)])
            (hash-set! cache key v)
            v))))

;; ── module path completion ────────────────────────────────────────────

(define (require-string-context? text line col)
  (and (require-context? text line col)
       (let* ([before (text-before text line col)]
              [open (last-open-paren before)]
              [prefix (racket-completion-prefix text line col)])
         (and open
              (let* ([inside (substring before (add1 open))]
                     [idx (- (string-length inside) (string-length prefix))])
                (and (>= idx 1)
                     (char=? (string-ref inside (sub1 idx)) #\")))))))

(define module-file-exts '(#".rkt" #".ss" #".rktl" #".rktd"))

(define (module-file? p)
  (and (file-exists? p)
       (member (path-get-extension p) module-file-exts)))

(define (module-name-of-rel rel)
  (define noext (regexp-replace #rx"[.](rkt|ss|rktl|rktd)$" rel ""))
  (regexp-replace #rx"(^|/)main$" noext ""))

(define (disk-module-names base-dir)
  (with-handlers ([exn:fail? (λ (_) '())])
    (for/list ([name (in-list (directory-list base-dir))]
               #:do [(define p (build-path base-dir name))]
               #:when (module-file? p))
      (module-name-of-rel (path->string name)))))

(define (local-module-candidates base-dir prefix)
  (exact-prefix-first
   (completion-rank
    (completion-filter (remove-duplicates (disk-module-names base-dir) equal?)
                       prefix))
   prefix))

(define (module-path-pool cache)
  (cache-get cache 'racket-module-paths module-paths))

(define (racket-module-path-context? text line col)
  (or (lang-context? text line col)
      (require-context? text line col)))

;; ── candidate pool ────────────────────────────────────────────────────

(define (keyword-names)
  (hash-keys keyword-categories))

;; text : full current input buffer
;; line/col : 0-based cursor point
;; seed : session-provided names (config defs + namespace symbols)
;; session-specs : raw require specs already evaluated in the session
(define (racket-completion-candidates text line col
                                      #:prefix [prefix #f]
                                      #:seed [seed '()]
                                      #:session-specs [session-specs '()]
                                      #:base-dir [base-dir (current-directory)]
                                      #:cache [cache #f])
  (define pref (or prefix (racket-completion-prefix text line col)))
  (cond
    [(racket-module-path-context? text line col)
     (cond
       [(require-string-context? text line col)
        (local-module-candidates base-dir pref)]
       [else
        (completion-choose (module-path-pool cache) pref)])]
    [else
     (define src (with-handlers ([exn:fail? (λ (_) #f)])
                   (analyze-source #f text)))
     (define src-specs (if src (module-analysis-specs src) '()))
     (define src-defs (if src
                          (map symbol->string (module-analysis-definitions src))
                          '()))
     (define src-bindings (if src (module-analysis-bindings src) '()))
     (define src-requires (if src (module-analysis-requires src) '()))
     (define all-specs (remove-duplicates
                        (append src-specs session-specs) equal?))
     (define exported
       (append*
        (for/list ([s (in-list all-specs)])
          (with-handlers ([exn:fail? (λ (_) '())])
            (spec-names s base-dir #f cache)))))
     ;; The token currently being typed is part of the raw text; drop it from
     ;; the local-word pool so the menu selects a real completion candidate.
     ;; Real definitions / namespace bindings equal to the prefix remain via
     ;; src-defs / src-bindings / seed (keeping exact full words available for
     ;; docs-follow).
     (define local-words
       (filter (λ (s) (not (string=? s pref))) (symbols-in-text text)))
     (define pool
       (append seed
               racket-api-names
               (keyword-names)
               src-defs
               src-bindings
               local-words
               exported))
     ;; Keep source requires referenced so future docs/completion changes can
     ;; reuse the same analysis without re-reading; they are already reflected
     ;; in namespace symbols after evaluation and in spec-names above.
     (void src-requires)
     (completion-choose pool pref)]))
