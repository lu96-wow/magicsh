#lang racket

;;; rebuild/magicsh/exec/forms.rkt
;;;
;;; Necessary first-class shell computation constructors used in s-expression
;;; mode: command invocation plus the computation algebra (seq/and/or/not/
;;; subshell/group/pipe).  These construct lazy computations; nothing runs
;;; until run-comp/run-source is called.
;;;
;;; Deliberately NOT here: redirections, heredoc/here-string, background,
;;; shell control-flow/function syntax, assignments, arithmetic commands and
;;; word expansion syntax.  Those belong to shell surface syntax and are
;;; bridged through exec/parse.rkt (shell-parse) / the AST layer; only add a
;;; native form when it has no shell equivalent or must interoperate with
;;; Racket values/context.

(require racket/list
         racket/string
         "computation.rkt"
         "context.rkt")

(provide
 sh-cmd sh-cmd*
 sh-seq sh-and sh-or sh-not sh-subshell sh-group sh-pipe
 comp-display)

(define (arg->string a)
  (cond
    [(string? a) a]
    [(number? a) (number->string a)]
    [(char? a) (string a)]
    [(symbol? a) (symbol->string a)]
    [else (format "~a" a)]))

;; (sh-cmd "echo" "hi") resolves the shell command dynamically at execution
;; time through the context invoker, so it sees the current config-env.
(define (sh-cmd program . args)
  (unless (string? program)
    (error 'sh-cmd "program must be a string, got: ~s" program))
  (define argv (cons program (map arg->string args)))
  (make-comp
   (λ (ctx)
     (define invoker (sh-ctx-invoker ctx))
     (unless invoker
       (error 'sh-cmd "execution context has no command invoker"))
     (invoker ctx argv))
   (string-join argv " ")))

(define (sh-cmd* program . args)
  (apply sh-cmd program
         (for/list ([a (in-list args)])
           (if (and (procedure? a) (procedure-arity-includes? a 0))
               (a)
               a))))

(define (sh-seq . comps)
  (unless (pair? comps)
    (error 'sh-seq "at least one computation is required"))
  (apply comp-seq (map normalize-comp comps)))

(define (sh-and . comps)
  (unless (pair? comps)
    (error 'sh-and "at least one computation is required"))
  (apply comp-and (map normalize-comp comps)))

(define (sh-or . comps)
  (unless (pair? comps)
    (error 'sh-or "at least one computation is required"))
  (apply comp-or (map normalize-comp comps)))

(define (sh-not comp)
  (comp-negate (normalize-comp comp)))

(define (sh-subshell comp)
  (comp-subshell (normalize-comp comp)))

(define (sh-group comp)
  (normalize-comp comp))

(define (sh-pipe . comps)
  (unless (pair? comps)
    (error 'sh-pipe "at least one computation is required"))
  (apply comp-pipe (map normalize-comp comps)))

(define (comp-display spec)
  (comp-description spec))
