#lang racket

;;; magicsh - pipeline stage planning and command display formatting

(require racket/list
         racket/string
         "../syntax/ast.rkt"
         "expand.rkt"
         "../state.rkt")

(provide
 (struct-out stage-plan) noop-command-handler
 expand-simple-command expand-command
 pipeline->display)

(define (noop-command-handler args st io)
  (values st 0))

(struct stage-plan
  (builtin? handler handler-args external-argv exe display-name redirs)
  #:transparent)

(define (expand-simple-command cmd st)
  (define args (append-map (λ (wt) (expand-word-token/env wt st))
                           (simple-command-words cmd)))
  (define redirs (expand-redirs (simple-command-redirs cmd) st))
  (values args redirs))

(define (expand-command cmd st)
  (expand-simple-command cmd st))

;; ── pipeline / command display helpers ────────────────────────────────

(define (word-token->display wt)
  (string-join
   (for/list ([p (in-list (word-token-pieces wt))])
     (cond
       [(lit? p) (lit-text p)]
       [(var? p) (string-append "$" (var-name p))]
       [else ""]))
   ""))

(define (redir->display r)
  (define kind (redir-kind r))
  (define fd (redir-fd r))
  (cond
    [(eq? kind 'dup)
     (format "~a>&~a" fd (redir-target r))]
    [else
     (define op (case kind
                  [(in) "<"]
                  [(append) ">>"]
                  [else ">"]))
     (define prefix
       (if (and (= fd 1) (memq kind '(out append))) "" (number->string fd)))
     (format "~a~a ~a" prefix op
             (word-token->display (redir-target r)))]))

(define (simple-command->display cmd)
  (string-join
   (append (map word-token->display (simple-command-words cmd))
           (map redir->display (simple-command-redirs cmd)))
   " "))

(define (direct-command->display cmd)
  (string-join
   (append (cons (direct-command-name cmd) (direct-command-args cmd))
           (map redir->display (direct-command-redirs cmd)))
   " "))

(define (stage-command->display cmd)
  (cond
    [(direct-command? cmd) (direct-command->display cmd)]
    [else (simple-command->display cmd)]))

(define (pipeline->display pl)
  (string-join (map stage-command->display (pipeline-commands pl)) " | "))
