#lang racket

;;; rebuild/magicsh/docs/async.rkt - small host-side docs mailbox
;;;
;;; A mailbox holds completed docs results and exposes a syncable event that
;;; returns 'docs without consuming the results.  The TUI loop waits on the
;;; event, then calls docs-mailbox-drain! to take all ready results.

(require racket/list)

(provide
 make-docs-mailbox
 docs-mailbox-post!
 docs-mailbox-drain!
 docs-mailbox-ready-evt)

(struct docs-mailbox
  (lock       ; semaphore guarding queue
   queue      ; box of reversed list
   ready)     ; semaphore, count = number of queued messages
  #:transparent)

(define (make-docs-mailbox)
  (docs-mailbox (make-semaphore 1) (box '()) (make-semaphore 0)))

(define (docs-mailbox-post! mb msg)
  (semaphore-wait (docs-mailbox-lock mb))
  (set-box! (docs-mailbox-queue mb) (cons msg (unbox (docs-mailbox-queue mb))))
  (semaphore-post (docs-mailbox-lock mb))
  (semaphore-post (docs-mailbox-ready mb))
  (void))

(define (docs-mailbox-drain! mb)
  (let loop ([acc '()])
    (cond
      [(semaphore-try-wait? (docs-mailbox-ready mb))
       (semaphore-wait (docs-mailbox-lock mb))
       (define msgs (reverse (unbox (docs-mailbox-queue mb))))
       (set-box! (docs-mailbox-queue mb) '())
       (semaphore-post (docs-mailbox-lock mb))
       (loop (append acc msgs))]
      [else acc])))

(define (docs-mailbox-ready-evt mb)
  (handle-evt (semaphore-peek-evt (docs-mailbox-ready mb))
              (λ (_) 'docs)))
