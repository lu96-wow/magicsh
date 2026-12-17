#lang racket

;;; magicsh - lower s-expression specs to the shared parser AST and display them

(require racket/list
         racket/string
         "../command.rkt"
         "../syntax/ast.rkt"
         "spec.rkt")

(provide
 spec->program sh-spec->program
 spec->background-program
 spec->single-pipeline
 spec->display)

(define (literal-word s)
  (word-token (list (lit s #t))))

(define (sh-redir->redir r)
  (define kind (sh-redir-kind r))
  (if (eq? kind 'dup)
      (redir 'dup (sh-redir-fd r) (sh-redir-target r))
      (redir kind (sh-redir-fd r) (literal-word (sh-redir-target r)))))

(define (sh-cmd-spec->simple-command spec)
  (simple-command
   (cons (literal-word (sh-cmd-spec-program spec))
         (map literal-word (sh-cmd-spec-args spec)))
   (map sh-redir->redir (sh-cmd-spec-redirs spec))))

(define (spec->pipeline-commands spec)
  (cond
    [(sh-cmd-spec? spec)
     (list (sh-cmd-spec->simple-command spec))]
    [(sh-invocation-spec? spec)
     (define inv (sh-invocation-spec-invocation spec))
     (list (direct-command
            (command-invocation-name inv)
            (command-invocation-args inv)
            (command-invocation-handler inv)
            (command-invocation-program inv)
            (map sh-redir->redir (sh-invocation-spec-redirs spec))))]
    [(sh-pipe-spec? spec)
     (append* (map spec->pipeline-commands (sh-pipe-spec-stages spec)))]
    [else
     (error 'sh-spec->program "expected cmd or pipe spec, got: ~a" spec)]))

(define (spec->single-pipeline spec)
  (pipeline (spec->pipeline-commands spec)))

(define (spec->items spec)
  (cond
    [(sh-and-spec? spec)
     (define ss (sh-and-spec-specs spec))
     (cons (cons 'start (spec->single-pipeline (car ss)))
           (for/list ([s (in-list (cdr ss))])
             (cons 'and (spec->single-pipeline s))))]
    [(sh-or-spec? spec)
     (define ss (sh-or-spec-specs spec))
     (cons (cons 'start (spec->single-pipeline (car ss)))
           (for/list ([s (in-list (cdr ss))])
             (cons 'or (spec->single-pipeline s))))]
    [else
     (list (cons 'start (spec->single-pipeline spec)))]))

(define (spec->program spec)
  (cond
    [(sh-seq-spec? spec)
     (append* (map spec->program (sh-seq-spec-specs spec)))]
    [(or (sh-cmd-spec? spec) (sh-invocation-spec? spec) (sh-pipe-spec? spec)
         (sh-and-spec? spec) (sh-or-spec? spec))
     (list (command-line (spec->items spec) #f))]
    [else
     (error 'sh-spec->program "not a shell spec: ~a" spec)]))

(define sh-spec->program spec->program)

(define (spec->background-program spec)
  (set! spec (normalize-spec spec))
  (unless (or (sh-cmd-spec? spec) (sh-pipe-spec? spec)
              (sh-invocation-spec? spec))
    (error 'sh-start "sh-start supports a single command/pipeline spec"))
  (list (command-line (list (cons 'start (spec->single-pipeline spec))) #t)))

(define (sh-cmd-spec->display spec)
  (string-join (cons (sh-cmd-spec-program spec)
                     (sh-cmd-spec-args spec))
               " "))

(define (sh-invocation-spec->display spec)
  (define inv (sh-invocation-spec-invocation spec))
  (string-join (cons (command-invocation-name inv)
                     (command-invocation-args inv))
               " "))

(define (spec->display spec)
  (cond
    [(sh-cmd-spec? spec) (sh-cmd-spec->display spec)]
    [(sh-invocation-spec? spec) (sh-invocation-spec->display spec)]
    [(sh-pipe-spec? spec)
     (string-join (map spec->display (sh-pipe-spec-stages spec)) " | ")]
    [(sh-and-spec? spec)
     (string-join (map spec->display (sh-and-spec-specs spec)) " && ")]
    [(sh-or-spec? spec)
     (string-join (map spec->display (sh-or-spec-specs spec)) " || ")]
    [(sh-seq-spec? spec)
     (string-join (map spec->display (sh-seq-spec-specs spec)) "; ")]
    [else "?"]))
