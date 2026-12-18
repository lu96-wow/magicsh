#lang racket

;;; magicsh - persistent s-exp REPL namespace creation and command collection

(require "deps.rkt"
         "../../global-state.rkt"
         "../command.rkt"
         "../control.rkt")

(provide
 (struct-out sexp-evaluator)
 sexp-evaluator-commands
 make-sexp-evaluator)

(struct sexp-evaluator (namespace dependencies registry) #:transparent)

;; Immutable snapshot for callers that just need the command table.
(define (sexp-evaluator-commands ev)
  (command-registry->table (sexp-evaluator-registry ev)))

(define (make-sexp-evaluator #:requires [requires (current-sexp-env-dependencies)])
  (unless (list? requires)
    (error 'make-sexp-evaluator "dependencies must be a list, got: ~s" requires))
  (define ns (make-base-namespace))
  ;; Attach declarations from the host namespace so the evaluator shares the
  ;; same shell runtime/status parameters and struct types as the REPL instead
  ;; of instantiating a second copy of magicsh's shell modules.
  (define sexp-mp `(file ,(path->string sexp-module-path)))
  (define builtins-mp `(file ,(path->string builtins-module-path)))
  (define command-mp `(file ,(path->string command-module-path)))
  (namespace-attach-module (current-namespace) sexp-mp ns)
  (namespace-attach-module (current-namespace) builtins-mp ns)
  (with-handlers ([exn? void])
    (namespace-attach-module (current-namespace) command-mp ns))
  (define racket-main-mp
    `(file ,(path->string (collection-file-path "main.rkt" "racket"))))
  (namespace-attach-module (current-namespace) racket-main-mp ns)
  ;; Attach any other dependency already declared in the host namespace; ignore
  ;; failures for modules the host namespace has not loaded.
  (define specs (map dependency->module-spec requires))
  (for ([spec (in-list specs)])
    (unless (or (equal? spec sexp-mp) (equal? spec builtins-mp)
                (equal? spec command-mp) (equal? spec racket-main-mp))
      (with-handlers ([exn? void])
        (namespace-attach-module (current-namespace) spec ns))))
  ;; Require configured dependencies in order.
  (for ([dep (in-list requires)] [spec (in-list specs)])
    (with-handlers ([exn? (λ (e)
                           (error 'make-sexp-evaluator
                                  "failed to require ~s: ~a"
                                  dep (exn-message e)))])
      (eval `(require ,spec) ns)))
  ;; Built-in global `work-path` variable: seeded from the global shell state
  ;; and resynchronized before each evaluation (see evaluator.rkt).
  (namespace-set-variable-value! 'work-path (work-path) #f ns)
  ;; Shadow `exit` so it unwinds through terminal cleanup rather than
  ;; terminating the Racket process directly.
  (namespace-set-variable-value!
   '__magicsh-exit-proc
   (λ (args)
     (define v (cond [(null? args) 0] [else (car args)]))
     (define code (if (exact-integer? v) v 0))
     (raise (shell-exit (format "exit ~a" code)
                        (current-continuation-marks)
                        code)))
   #f ns)
  ;; Collect command lambdas before shadowing Racket `exit` with our shell-exit
  ;; wrapper below; otherwise the exported builtin `exit` command would be lost
  ;; from the shell command environment.
  (define commands (collect-commands ns))
  (eval '(define (exit . args) (__magicsh-exit-proc args)) ns)
  (sexp-evaluator ns requires (make-command-registry commands)))

(define (collect-commands ns)
  ;; Collect callable command values exported by the configured dependencies
  ;; (e.g. builtins/registry: pwd, echo, cd, ... plus ls external wrapper).
  (define entries '())
  (for ([sym (in-list (namespace-mapped-symbols ns))])
    (define v (with-handlers ([exn? (λ (e) #f)])
                (namespace-variable-value sym #t (λ () #f) ns)))
    (cond
      [(command? v) (set! entries (cons v entries))]
      [(external-command? v) (set! entries (cons v entries))]))
  (make-command-table (reverse entries)))
