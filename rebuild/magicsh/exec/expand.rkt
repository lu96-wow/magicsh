#lang racket

;;; rebuild/magicsh/exec/expand.rkt
;;;
;;; Runtime side of shell word/redirection expansion over the rebuild
;;; execution context: variables come from config-env/runtime-env, command
;;; substitution goes through the explicit source-runner hook, and globbing
;;; uses the runtime-env cwd (never mutating Racket's process cwd).

(require racket/path
         racket/port
         file/glob
         "../syntax/ast.rkt"
         "../syntax/word-expand.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "context.rkt"
         "io.rkt")

(provide
 expand-word-token/ctx
 expand-word-token->string/ctx
 expand-redirs/ctx
 glob-matches/ctx)

(define (glob-matches/ctx pattern ctx)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (parameterize ([current-directory (if (directory-exists? cwd) cwd (current-directory))])
    (define cwd-abs (simplify-path (path->complete-path (current-directory))))
    (for/list ([p (in-list (glob pattern))])
      (define abs (simplify-path (path->complete-path p)))
      (if (absolute-path? pattern)
          (path->string abs)
          (path->string (find-relative-path cwd-abs abs))))))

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
        #f #f #f))
  ;; Command substitution runs in an isolated subshell: discard resulting
  ;; config-env/runtime-env changes, keep only captured stdout.
  (sh-ctx-eval-source (sh-ctx-with-io ctx cap-io) source)
  (regexp-replace #rx"[\r\n]+$" (get-output-string out) ""))

(define (expansion-callbacks ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (values
   (λ (name) (shell-var-ref cfg rt name))
   (λ (source) (run-command-substitution ctx source))
   (λ (pattern) (glob-matches/ctx pattern ctx))))

(define (expand-word-token/ctx wt ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define-values (lookup cmdsub glob) (expansion-callbacks ctx))
  (expand-word-token wt
                     (runtime-env-status rt)
                     lookup
                     #:cmdsub cmdsub
                     #:glob glob
                     #:args (runtime-env-args rt)))

(define (expand-word-token->string/ctx wt ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define-values (lookup cmdsub _glob) (expansion-callbacks ctx))
  (define fields
    (expand-word-token wt
                       (runtime-env-status rt)
                       lookup
                       #:cmdsub cmdsub
                       #:no-split? #t
                       #:args (runtime-env-args rt)))
  (if (null? fields) "" (car fields)))

(define (expand-redirs/ctx redirs ctx)
  (for/list ([r (in-list redirs)])
    (define kind (redir-kind r))
    (cond
      [(eq? kind 'dup)
       (list 'dup (redir-fd r) (redir-target r))]
      [else
       (define wts (expand-word-token/ctx (redir-target r) ctx))
       (unless (= (length wts) 1)
         (error 'magicsh "ambiguous redirect"))
       (list kind (redir-fd r) (car wts))])))
