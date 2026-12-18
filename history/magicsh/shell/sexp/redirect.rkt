#lang racket

;;; magicsh - redirection composition for first-class shell computations

(require racket/list
         "../syntax/ast.rkt"
         "../exec/computation.rkt"
         "../exec/transform.rkt"
         "forms.rkt")

(provide sh-redirect)

(define (literal-word s)
  (word-token (list (lit s #t))))

(define (make-redir fd kind target)
  (if (eq? kind 'dup)
      (redir 'dup fd target)
      (redir kind fd (literal-word target))))

(define (redirect-command cmd fd kind target)
  (define r (make-redir fd kind target))
  (cond
    [(simple-command? cmd)
     (struct-copy simple-command cmd
                  [redirs (append (simple-command-redirs cmd) (list r))])]
    [(direct-command? cmd)
     (struct-copy direct-command cmd
                  [redirs (append (direct-command-redirs cmd) (list r))])]
    [else #f]))

(define (redirect-commands cmds fd kind target)
  (define n (length cmds))
  (define indexes
    (cond
      [(= fd 0) (list 0)]
      [(= fd 1) (list (sub1 n))]
      [else (range n)]))
  (for/list ([i (in-range n)] [cmd (in-list cmds)])
    (if (member i indexes)
        (or (redirect-command cmd fd kind target)
            (error 'sh-redirect "cannot redirect command: ~a" cmd))
        cmd)))

(define (redirect-ast ast fd kind target)
  (cond
    [(pipeline? ast)
     (pipeline (redirect-commands (pipeline-commands ast) fd kind target)
               (pipeline-stderr-pipes ast))]
    [(or (simple-command? ast) (direct-command? ast))
     (redirect-command ast fd kind target)]
    [else #f]))

(define (sh-redirect spec fd kind target)
  (define comp (normalize-spec spec))
  (unless (and (exact-nonnegative-integer? fd) (memv fd '(0 1 2))
               (memq kind '(in out append dup)))
    (error 'sh-redirect "invalid redirection fd/kind"))
  (unless (if (eq? kind 'dup)
              (exact-integer? target)
              (string? target))
    (error 'sh-redirect "invalid redirection target"))
  (define ast (comp->ast comp))
  (cond
    [(and ast (redirect-ast ast fd kind target))
     => (λ (ast*) (pipeline-ast->computation ast* #f))]
    [else
     (comp-with-redirs comp (list (make-redir fd kind target)))]))
