#lang racket

;;; magicsh - asynchronous job notice tracking for the REPL UI
;;;
;;; Responsibility: compare the shell job table across reaps and produce
;;; "Done"/"Stopped" notification lines exactly once per state transition.
;;; Job reaping itself lives in shell/jobs/reap.rkt.

(require "../shell/jobs/table.rkt"
         "../shell/jobs/reap.rkt")

(provide
 make-job-notice-tracker
 job-notice-tracker-sync!
 job-notice-tracker-poll!)

(struct job-notice-tracker (known))

(define (make-job-notice-tracker)
  (job-notice-tracker (make-hasheqv)))

;; Record currently live jobs without emitting notices (baseline after a
;; command/initial session).
(define (job-notice-tracker-sync! tr)
  (define known (job-notice-tracker-known tr))
  (define rt (current-shell-runtime))
  (define present (make-hasheqv))
  (for ([j (in-list (runtime-jobs-list rt))])
    (define id (job-id j))
    (hash-set! present id #t)
    (unless (eq? (job-state j) 'done)
      (hash-set! known id (job-state j))))
  (for ([id (in-list (hash-keys known))])
    (unless (hash-has-key? present id)
      (hash-remove! known id)))
  (void))

;; Reap and return new Done/Stopped notice lines.  Newly observed jobs are
;; recorded silently: foreground stops print their own notification from the
;; executor.
(define (job-notice-tracker-poll! tr)
  (define known (job-notice-tracker-known tr))
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (define notices '())
  (define present (make-hasheqv))
  (for ([j (in-list (runtime-jobs-list rt))])
    (define id (job-id j))
    (define state (job-state j))
    (hash-set! present id #t)
    (define old (hash-ref known id #f))
    (cond
      [(eq? state 'done)
       (unless (eq? old 'done)
         (set! notices
               (append notices
                       (list (format "[~a] Done    ~a" id (job-command j))))))
       (runtime-remove-job! rt id)
       (hash-remove! known id)]
      [(and old (not (eq? old state)))
       (when (eq? state 'stopped)
         (set! notices
               (append notices
                       (list (format "[~a] Stopped    ~a" id (job-command j))))))
       (hash-set! known id state)]
      [(not old)
       (hash-set! known id state)]
      [else (void)]))
  (for ([id (in-list (hash-keys known))])
    (unless (hash-has-key? present id)
      (hash-remove! known id)))
  notices)
