#lang racket

;;; rebuild/magicsh/exec/host.rkt
;;;
;;; Host boundary for operations outside the pure shell model.
;;;
;;;   spawn-external : simple external command bridge for fake hosts and
;;;                    non-pipeline callers (io -> status)
;;;   process-ops    : optional full Linux process/signal/job backend
;;;
;;; Fake test hosts pass only spawn-external (process-ops = #f); the default
;;; host provides the Linux backend that bypasses Racket's subprocess/signal
;;; machinery.

(require "../os/process-ops.rkt"
         "linux-backend.rkt")

(provide
 (struct-out host)
 make-host
 default-host)

(struct host (spawn-external process-ops) #:transparent)

(define (make-host spawn-external [process-ops #f])
  (unless (procedure? spawn-external)
    (error 'make-host "spawn-external must be a procedure"))
  (unless (or (not process-ops) (process-ops? process-ops))
    (error 'make-host "process-ops must be process-ops or #f"))
  (host spawn-external process-ops))

(define default-host (host linux-spawn-external linux-process-ops))
