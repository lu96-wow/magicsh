#lang racket

;;; magicsh/exec/expand.rkt
;;;
;;; Runtime side of shell word/redirection expansion over the
;;; execution context: variables come from config-env/runtime-env, command
;;; substitution goes through the explicit source-runner hook, and globbing
;;; uses the runtime-env cwd (never mutating Racket's process cwd).

(require racket/path
         racket/port
         file/glob
         "../ast/model.rkt"
         "../syntax/word-expand.rkt"
         "../syntax/lexer.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../posix/options.rkt"
         "../os/linux/process.rkt"
         "assign.rkt"
         "context.rkt"
         "control.rkt"
         "subshell.rkt"
         "io.rkt")

(provide
 expand-word-token/ctx
 expand-word-token/ctx-result
 expand-word-token->string/ctx
 expand-word-token->string/ctx-result
 expand-words/ctx-result
 expand-assignments/ctx-result
 expand-word-fragment/ctx
 expand-word-fragment/ctx-result
 expand-heredoc-body/ctx-result
 expand-redirs/ctx
 expand-redirs/ctx-result
 glob-matches/ctx
 ctx-ifs
 call-with-expansion-cmdsub-status)

(define (glob-matches/ctx pattern ctx)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (parameterize ([current-directory (if (directory-exists? cwd) cwd (current-directory))])
    (define cwd-abs (simplify-path (path->complete-path (current-directory))))
    (for/list ([p (in-list (glob pattern))])
      (define abs (simplify-path (path->complete-path p)))
      (if (absolute-path? pattern)
          (path->string abs)
          (path->string (find-relative-path cwd-abs abs))))))

;; Expansion-local register for the exit status of the last command
;; substitution performed while expanding one simple command.  POSIX uses it
;; as the command status when expansion yields no command name.
(define current-cmdsub-status (make-parameter #f))

(define (call-with-expansion-cmdsub-status thunk)
  (define status-box (box #f))
  (define results
    (parameterize ([current-cmdsub-status status-box])
      (call-with-values thunk list)))
  (apply values (append results (list (unbox status-box)))))

(define (run-command-substitution ctx source)
  (define out (open-output-string))
  (define top-io (sh-ctx-io ctx))
  (define cap-io
    (io (io-read-fn top-io)
        (λ (v) (io-write-value! out v))
        (io-err-fn top-io)
        (λ () (io-flush top-io))
        (λ () (void))
        #f
        #f #f #f
        (hash)
        (io-read-buffer top-io)))
  ;; Command substitution runs in an isolated subshell: discard resulting
  ;; config-env/runtime-env changes, keep only captured stdout, and let
  ;; `exit` terminate only the substitution frame.
  (define-values (_ctx* status)
    (parameterize ([current-subshell-depth (add1 (current-subshell-depth))])
      (run-subshell-body
       ctx
       (λ (entry)
         (sh-ctx-eval-source (sh-ctx-with-io entry cap-io) source)))))
  (define status-box (current-cmdsub-status))
  (when (box? status-box) (set-box! status-box status))
  (regexp-replace #rx"[\r\n]+$" (get-output-string out) ""))

(define (expansion-callbacks ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (values
   (λ (name)
     (cond
       [(string=? name "$") (number->string (current-pid))]
       [(string=? name "!")
        (define pid (runtime-env-last-bg-pid rt))
        (and pid (number->string pid))]
       [(string=? name "-") (shell-option-flags rt)]
       [else (shell-var-value cfg rt name)]))
   (λ (source) (run-command-substitution ctx source))
   (λ (pattern) (glob-matches/ctx pattern ctx))))

(define (ctx-nounset? ctx)
  (shell-option-enabled? (sh-ctx-runtime ctx) 'nounset))

(define (ctx-glob ctx glob)
  (and glob
       (not (shell-option-enabled? (sh-ctx-runtime ctx) 'noglob))
       glob))

(define (ctx-ifs ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  ;; An explicitly unset IFS tombstone restores the default whitespace IFS;
  ;; an explicitly empty IFS ("") disables field splitting.
  (cond
    [(config-tombstone? (config-env-var-entry cfg "IFS")) " \t\n"]
    [else
     (define v (shell-var-ref cfg rt "IFS"))
     (if v v " \t\n")]))

(define (apply-expansion-assigns ctx assigns)
  ;; Expansion side effects (${var:=word}, $((x=...))) update shell variables
  ;; in config-env.  Assignments are ordered; later entries win.
  (define rt (sh-ctx-runtime ctx))
  (define cfg*
    (for/fold ([cfg (sh-ctx-config ctx)]) ([a (in-list assigns)])
      (assign-var cfg rt (car a) (cdr a) ctx)))
  (if (eq? cfg* (sh-ctx-config ctx))
      ctx
      (sh-ctx-with-config ctx cfg*)))

(define (expand-heredoc-parts/ctx-result parts ctx)
  ;; Expand structured here-document word parts (no splitting/globbing).
  (define rt (sh-ctx-runtime ctx))
  (define-values (lookup cmdsub _glob) (expansion-callbacks ctx))
  (define-values (fields assigns)
    (expand-word-token/result parts
                              (runtime-env-status rt)
                              lookup
                              #:cmdsub cmdsub
                              #:glob #f
                              #:no-split? #t
                              #:nounset? (ctx-nounset? ctx)
                              #:args (runtime-env-args rt)
                              #:ifs (ctx-ifs ctx)
                              #:zero (runtime-env-shell-name rt)))
  (values (if (null? fields) "" (string-join fields " "))
          (apply-expansion-assigns ctx assigns)))

(define (expand-heredoc-body/ctx-result text ctx)
  ;; Compatibility helper for raw fragments parsed at expansion time.
  (expand-heredoc-parts/ctx-result (scan-heredoc-fragment text) ctx))

(define (expand-word-fragment/ctx-result text ctx)
  (expand-heredoc-body/ctx-result text ctx))

(define (expand-word-fragment/ctx text ctx)
  ;; Compatibility wrapper: returns expanded text, discarding ctx changes.
  (define-values (text* _ctx) (expand-word-fragment/ctx-result text ctx))
  text*)

(define (expand-word-token/ctx-result wt ctx)
  (define rt (sh-ctx-runtime ctx))
  (define-values (lookup cmdsub glob) (expansion-callbacks ctx))
  (define-values (fields assigns)
    (expand-word-token/result wt
                              (runtime-env-status rt)
                              lookup
                              #:cmdsub cmdsub
                              #:glob (ctx-glob ctx glob)
                              #:nounset? (ctx-nounset? ctx)
                              #:args (runtime-env-args rt)
                              #:ifs (ctx-ifs ctx)
                              #:zero (runtime-env-shell-name rt)))
  (values fields (apply-expansion-assigns ctx assigns)))

(define (expand-word-token/ctx wt ctx)
  (define-values (fields _ctx) (expand-word-token/ctx-result wt ctx))
  fields)

;; Expand a list of word tokens left-to-right, threading expansion side
;; effects (${var:=...}, arithmetic assignments) through ctx.
(define (expand-words/ctx-result words ctx)
  (for/fold ([acc '()] [ctx ctx]) ([wt (in-list words)])
    (define-values (fields ctx*) (expand-word-token/ctx-result wt ctx))
    (values (append acc fields) ctx*)))

;; Expand command/assignment prefix values (no splitting or globbing).
(define (expand-assignments/ctx-result assignments ctx)
  (for/fold ([acc '()] [ctx ctx]) ([a (in-list assignments)])
    (define-values (value ctx*)
      (expand-word-token->string/ctx-result (cdr a) ctx))
    (values (append acc (list (cons (car a) value))) ctx*)))

(define (expand-word-token->string/ctx-result wt ctx)
  (define rt (sh-ctx-runtime ctx))
  (define-values (lookup cmdsub _glob) (expansion-callbacks ctx))
  (define-values (fields assigns)
    (expand-word-token/result wt
                              (runtime-env-status rt)
                              lookup
                              #:cmdsub cmdsub
                              #:no-split? #t
                              #:nounset? (ctx-nounset? ctx)
                              #:args (runtime-env-args rt)
                              #:ifs (ctx-ifs ctx)
                              #:zero (runtime-env-shell-name rt)))
  (values (if (null? fields) "" (car fields))
          (apply-expansion-assigns ctx assigns)))

(define (expand-word-token->string/ctx wt ctx)
  (define-values (s _ctx) (expand-word-token->string/ctx-result wt ctx))
  s)

(define (parse-dup-target-runtime val)
  (cond
    [(member val '("-" "-1")) -1]
    [else
     (define n (string->number val))
     (if (and n (exact-nonnegative-integer? n))
         n
         (error 'magicsh "invalid fd target: ~a" val))]))

(define (expand-redirs/ctx-result redirs ctx)
  (for/fold ([acc '()] [ctx ctx])
            ([r (in-list redirs)])
    (define kind (redir-kind r))
    (define fd (redir-fd r))
    (cond
      [(eq? kind 'dup)
       (define target (redir-target r))
       (cond
         [(word-token? target)
          (define-values (val ctx*) (expand-word-token->string/ctx-result target ctx))
          (define fields (list 'dup fd (parse-dup-target-runtime val)))
          (values (append acc (list fields)) ctx*)]
         [else
          (values (append acc (list (list 'dup fd target))) ctx)])]
      [(eq? kind 'heredoc)
       (define target (redir-target r))
       (cond
         [(heredoc-body? target)
          (define-values (text ctx*)
            (expand-heredoc-parts/ctx-result (heredoc-body-parts target) ctx))
          (values (append acc (list (list 'heredoc fd text))) ctx*)]
         [else
          (error 'magicsh "here-document body was not attached")])]
      [(eq? kind 'herestring)
       (define target (redir-target r))
       (define-values (text ctx*) (expand-word-token->string/ctx-result target ctx))
       (values (append acc (list (list 'heredoc fd (string-append text "\n"))))
               ctx*)]
      [else
       (define-values (wts ctx*) (expand-word-token/ctx-result (redir-target r) ctx))
       (unless (= (length wts) 1)
         (error 'magicsh "ambiguous redirect"))
       (values (append acc (list (list kind fd (car wts)))) ctx*)])))

(define (expand-redirs/ctx redirs ctx)
  (define-values (expanded _ctx) (expand-redirs/ctx-result redirs ctx))
  expanded)
