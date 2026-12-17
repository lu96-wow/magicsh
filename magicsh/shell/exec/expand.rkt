#lang racket

;;; magicsh - command word/redirection expansion against shell state

(require "../syntax/ast.rkt"
         "../syntax/expand.rkt"
         "../state.rkt"
         "../env.rkt")

(provide expand-word-token/env expand-redirs)

(define (expand-word-token/env wt st)
  (expand-word-token wt (shell-state-status st) (env-lookup st)))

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
