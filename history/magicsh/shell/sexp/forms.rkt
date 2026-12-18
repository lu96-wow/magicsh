#lang racket

;;; magicsh - first-class s-expression shell forms/combinators
;;;
;;; These constructors build computations; they do not execute anything until
;;; sh-run is called.  Plain Racket lambda/if/let remain the control-flow and
;;; composition mechanism.

(require racket/list
         "../command.rkt"
         "../syntax/ast.rkt"
         "../exec/computation.rkt"
         "../exec/transform.rkt")

(provide
 sh-spec? normalize-spec
 sh-cmd sh-cmd*
 sh-pipe sh-and sh-or sh-seq sh-list
 sh-group sh-subshell sh-not
 comp-display)

(define (arg->string a)
  (cond
    [(string? a) a]
    [(number? a) (number->string a)]
    [(char? a) (string a)]
    [else (format "~a" a)]))

(define (literal-word s)
  (word-token (list (lit s #t))))

(define (invocation->direct-command inv)
  (direct-command (command-invocation-name inv)
                  (command-invocation-args inv)
                  (command-invocation-handler inv)
                  (command-invocation-program inv)
                  '()))

(define (argv->command-ast argv)
  (simple-command (map literal-word argv) '() '() #f))

(define (normalize-spec s)
  (cond
    [(sh-comp? s) s]
    [(command-invocation? s)
     (command-ast->computation (invocation->direct-command s))]
    [(or (command? s) (external-command? s))
     (normalize-spec (s))]
    [(procedure? s)
     ;; A plain procedure is itself a computation: ctx -> (values ctx status).
     (make-comp s #f "computation")]
    [else (error 'magicsh-spec "not a shell computation: ~a" s)]))

(define (sh-spec? x)
  (or (sh-comp? x)
      (command-invocation? x)
      (command? x)
      (external-command? x)
      (procedure? x)))

(define (nonempty-description c [fallback ""])
  (define d (comp-description c))
  (if (and d (not (string=? d ""))) d fallback))

(define (comp-display s)
  (nonempty-description (normalize-spec s) "computation"))

(define (sh-cmd program . args)
  (cond
    [(string? program)
     (command-ast->computation
      (argv->command-ast (cons program (map arg->string args))))]
    [(command-invocation? program)
     (unless (null? args)
       (error 'sh-cmd "cannot add args to a command invocation"))
     (command-ast->computation (invocation->direct-command program))]
    [(procedure? program)
     (define inv (apply program (map arg->string args)))
     (unless (command-invocation? inv)
       (error 'sh-cmd "callable program must return a command-invocation, got: ~a" inv))
     (command-ast->computation (invocation->direct-command inv))]
    [else
     (error 'sh-cmd "program must be a string or command lambda, got: ~a" program)]))

(define (sh-cmd* program . args)
  (apply sh-cmd program
         (for/list ([a (in-list args)])
           (if (procedure? a) (a) a))))

(define (stage->pipeline-parts comp)
  (define ast (comp->ast comp))
  (cond
    [(pipeline? ast)
     (values (pipeline-commands ast)
             (pipeline-stderr-pipes ast))]
    [(or (simple-command? ast) (direct-command? ast))
     (values (list ast) '())]
    [else
     (values (list (comp->direct-command
                    comp (nonempty-description comp "stage")))
             '())]))

(define (sh-pipe . stages)
  (unless (pair? stages)
    (error 'sh-pipe "at least one stage required"))
  (define comps (map normalize-spec stages))
  (define-values (cmds pipes _first?)
    (for/fold ([cmds '()] [pipes '()] [first? #t])
              ([c (in-list comps)])
      (define-values (stage-cmds stage-pipes)
        (stage->pipeline-parts c))
      (cond
        [first?
         (values stage-cmds stage-pipes #f)]
        [else
         (values (append cmds stage-cmds)
                 (append pipes (list #f) stage-pipes)
                 #f)])))
  (pipeline-ast->computation (pipeline cmds pipes) #f))

(define (sh-and . specs)
  (unless (pair? specs) (error 'sh-and "at least one spec required"))
  (apply comp-and (map normalize-spec specs)))

(define (sh-or . specs)
  (unless (pair? specs) (error 'sh-or "at least one spec required"))
  (apply comp-or (map normalize-spec specs)))

(define (sh-seq . specs)
  (unless (pair? specs) (error 'sh-seq "at least one spec required"))
  (apply comp-seq (map normalize-spec specs)))

(define sh-list sh-seq)

(define (sh-group spec)
  (normalize-spec spec))

(define (sh-subshell spec)
  (comp-subshell (normalize-spec spec)))

(define (sh-not spec)
  (comp-negate (normalize-spec spec)))
