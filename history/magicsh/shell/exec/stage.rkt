#lang racket

;;; magicsh - low-level pipeline stage planning and word expansion

(require racket/list
         "../syntax/ast.rkt"
         "expand.rkt"
         "../state.rkt")

(provide
 (struct-out stage-plan)
 noop-command-handler
 expand-simple-command)

(define (noop-command-handler args st io)
  (values st 0))

(struct stage-plan
  (builtin? handler handler-args external-argv exe display-name redirs
             assignments negated?)
  #:transparent)

(define (expand-simple-command cmd st)
  (define args (append-map (λ (wt) (expand-word-token/env wt st))
                           (simple-command-words cmd)))
  (define redirs (expand-redirs (simple-command-redirs cmd) st))
  (define assignments
    (for/list ([a (in-list (simple-command-assignments cmd))])
      (cons (car a) (expand-word-token->string/env (cdr a) st))))
  (values args redirs assignments))
