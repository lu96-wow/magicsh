#lang racket

;;; rebuild/magicsh/exec/session-hook.rkt
;;;
;;; Session-local bridge used by s-expression runtime helpers such as
;;; `sh-run`.  The evaluator parameterizes `current-session-hook` with a
;;; closure that invokes the explicit run-source boundary and threads the
;;; updated config-env/runtime-env back into the evaluator loop.
;;;
;;; This is a dynamic parameter, not a global mutable state cell: outside an
;;; active evaluator invocation `current-session-hook` is #f and sh-run errors.

(provide
 current-session-hook
 call-session-hook)

;; hook : (spec, #:io io-or-#f, #:host host-or-#f) -> exact-integer status
(define current-session-hook (make-parameter #f))

(define (call-session-hook spec #:io [io #f] #:host [host #f])
  (define hook (current-session-hook))
  (unless (procedure? hook)
    (error 'sh-run
           "no active s-expression shell session for this evaluation"))
  (hook spec #:io io #:host host))
