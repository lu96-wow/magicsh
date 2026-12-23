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

(struct host (spawn-external process-ops exec-replace) #:transparent)

(define (make-host spawn-external [process-ops #f] [exec-replace #f])
  (unless (procedure? spawn-external)
    (error 'make-host "spawn-external must be a procedure"))
  (unless (or (not process-ops) (process-ops? process-ops))
    (error 'make-host "process-ops must be process-ops or #f"))
  (unless (or (not exec-replace) (procedure? exec-replace))
    (error 'make-host "exec-replace must be a procedure or #f"))
  (host spawn-external process-ops exec-replace))

(define default-host
  (host linux-spawn-external linux-process-ops linux-exec-replace!))
