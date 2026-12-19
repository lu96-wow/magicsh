#lang racket

;;; rebuild/magicsh/app/input-pump.rkt - one-shot input reader pump
;;;
;;; Responsibility: read tui events on a green thread, but only while armed.
;;; The interactive shell must never have a `read-event` in flight while a
;;; foreground child owns the tty, so the main loop arms exactly one read per
;;; idle iteration and consumes the result before running a command.

(provide
 make-input-pump
 input-pump-evt
 input-pump-arm!
 input-pump-take!
 input-pump-stop!)

(struct input-pump (arm-proc take-proc wake-evt stop-proc) #:transparent)

(define (input-pump-evt p) (input-pump-wake-evt p))
(define (input-pump-arm! p) ((input-pump-arm-proc p)))
(define (input-pump-take! p) ((input-pump-take-proc p)))
(define (input-pump-stop! p) ((input-pump-stop-proc p)))

(define (make-input-pump read-fn)
  (unless (procedure? read-fn)
    (error 'make-input-pump "read-fn must be a procedure"))
  (define arm-sem (make-semaphore 0))
  (define ready-sem (make-semaphore 0))
  (define box #f)
  (define armed? #f)
  (define reader
    (thread
     (λ ()
       (let loop ()
         (semaphore-wait arm-sem)
         (define ev (read-fn))
         (set! box ev)
         (semaphore-post ready-sem)
         (loop)))))
  (define (arm!)
    (unless armed?
      (set! armed? #t)
      (semaphore-post arm-sem)))
  (define (take!)
    (semaphore-wait ready-sem)
    (set! armed? #f)
    (define ev box)
    (set! box #f)
    ev)
  (define (stop!)
    (set! armed? #f)
    (with-handlers ([exn? void]) (kill-thread reader)))
  (define evt
    (handle-evt (semaphore-peek-evt ready-sem) (λ (_) 'input)))
  (input-pump arm! take! evt stop!))
