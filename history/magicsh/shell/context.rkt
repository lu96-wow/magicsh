#lang racket

;;; magicsh - explicit shell execution context
;;;
;;; A computation is a function from sh-ctx to (values ctx' status).  The
;;; context is immutable and threaded explicitly; no ambient executor state is
;;; used inside the semantic core.

(require "state.rkt"
         "io.rkt"
         "jobs/table.rkt"
         "command.rkt")

(provide
 (struct-out sh-ctx)
 (struct-out shell-function)
 sh-ctx-with-state sh-ctx-with-status
 sh-ctx-with-io sh-ctx-with-runtime sh-ctx-with-commands)

(struct sh-ctx (state io runtime commands) #:transparent)

;; First-class shell function value: proc accepts (argv ctx) and returns
;; (values ctx' status).  argv is the explicit current call-frame argument list.
(struct shell-function (name proc) #:transparent)

(define (sh-ctx-with-state ctx state)
  (sh-ctx state (sh-ctx-io ctx) (sh-ctx-runtime ctx) (sh-ctx-commands ctx)))

(define (sh-ctx-with-status ctx status)
  (sh-ctx-with-state ctx (shell-state-with-status (sh-ctx-state ctx) status)))

(define (sh-ctx-with-io ctx io)
  (sh-ctx (sh-ctx-state ctx) io (sh-ctx-runtime ctx) (sh-ctx-commands ctx)))

(define (sh-ctx-with-runtime ctx runtime)
  (sh-ctx (sh-ctx-state ctx) (sh-ctx-io ctx) runtime (sh-ctx-commands ctx)))

(define (sh-ctx-with-commands ctx commands)
  (sh-ctx (sh-ctx-state ctx) (sh-ctx-io ctx) (sh-ctx-runtime ctx) commands))
