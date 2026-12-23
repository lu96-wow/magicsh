#lang racket

;;; rebuild/magicsh/exec/session-hook.rkt
;;;
;;; Session-local bridge used by s-expression runtime helpers such as
;;; `sh-run` and `print-env`.  The evaluator parameterizes
;;; `current-session-hook` with a closure that invokes the explicit
;;; run-source boundary and threads the updated config-env/runtime-env back
;;; into the evaluator loop; `current-env-hook` exposes the current
;;; (config-env, runtime-env, racket-context) values for inspection.
;;;
;;; This is a dynamic parameter, not a global mutable state cell: outside an
;;; active evaluator invocation `current-session-hook` is #f and sh-run errors.

(provide
 current-session-hook
 call-session-hook
 current-env-hook
 call-env-hook
 current-config-set-hook
 call-config-set-hook
 current-effect-hook
 call-effect-hook)

;; hook : (spec, #:io io-or-#f, #:host host-or-#f) -> exact-integer status
(define current-session-hook (make-parameter #f))

(define (call-session-hook spec #:io [io #f] #:host [host #f])
  (define hook (current-session-hook))
  (unless (procedure? hook)
    (error 'sh-run
           "no active s-expression shell session for this evaluation"))
  (hook spec #:io io #:host host))

;; hook : () -> (values config-env runtime-env racket-context)
(define current-env-hook (make-parameter #f))

(define (call-env-hook)
  (define hook (current-env-hook))
  (unless (procedure? hook)
    (error 'print-env
           "no active s-expression shell session for environment inspection"))
  (hook))

;; hook : (config-env) -> config-env'
(define current-config-set-hook (make-parameter #f))

(define (call-config-set-hook cfg)
  (define hook (current-config-set-hook))
  (unless (procedure? hook)
    (error 'env-use
           "no active s-expression shell session for setting config-env"))
  (hook cfg))

;; Optional effect recorder used by repl definition/binding forms.
(define current-effect-hook (make-parameter #f))

(define (call-effect-hook kind detail)
  (define hook (current-effect-hook))
  (when (procedure? hook)
    (hook kind detail))
  (void))
