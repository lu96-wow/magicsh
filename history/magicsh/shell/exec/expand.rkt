#lang racket

;;; magicsh - command word/redirection expansion against shell state
;;;
;;; Runtime side of expansion: wires shell state (status/env/cwd) plus
;;; command-substitution and glob callbacks into the pure expander.

(require racket/path
         file/glob
         "../syntax/ast.rkt"
         "../syntax/expand.rkt"
         "../state.rkt"
         "../env.rkt")

(provide
 current-cmdsub-executor
 expand-word-token/env
 expand-word-token->string/env
 expand-redirs)

;; Set by shell/exec/program.rkt while executing a program: (source state) ->
;; captured stdout with trailing newlines stripped.
(define current-cmdsub-executor (make-parameter #f))

(define (glob-matches pattern cwd)
  (define old-dir (current-directory))
  (define dir (if (and cwd (directory-exists? cwd)) cwd old-dir))
  (parameterize ([current-directory dir])
    (define cwd-abs
      (simplify-path (path->complete-path (current-directory))))
    (for/list ([p (in-list (glob pattern))])
      (define abs (simplify-path (path->complete-path p)))
      (if (absolute-path? pattern)
          (path->string abs)
          (path->string (find-relative-path cwd-abs abs))))))

(define (expansion-callbacks st)
  (values
   (λ (source)
     (define exec (current-cmdsub-executor))
     (unless exec
       (error 'magicsh "command substitution is not available here"))
     (exec source st))
   (λ (pattern)
     (glob-matches pattern (shell-state-cwd st)))))

(define (expand-word-token/env wt st)
  (define-values (cmdsub glob) (expansion-callbacks st))
  (expand-word-token wt
                     (shell-state-status st)
                     (env-lookup st)
                     #:cmdsub cmdsub
                     #:glob glob
                     #:args (shell-state-args st)))

;; Expand a word as a single string for assignment values: no field splitting
;; and no pathname expansion.
(define (expand-word-token->string/env wt st)
  (define-values (cmdsub _glob) (expansion-callbacks st))
  (define fields
    (expand-word-token wt
                       (shell-state-status st)
                       (env-lookup st)
                       #:cmdsub cmdsub
                       #:no-split? #t
                       #:args (shell-state-args st)))
  (if (null? fields) "" (car fields)))

(define (expand-redirs redirs st)
  (for/list ([r (in-list redirs)])
    (define kind (redir-kind r))
    (cond
      [(eq? kind 'dup) (list 'dup (redir-fd r) (redir-target r))]
      [else
       (define wts (expand-word-token/env (redir-target r) st))
       (unless (= (length wts) 1)
         (error 'magicsh "ambiguous redirect"))
       (list kind (redir-fd r) (car wts))])))
