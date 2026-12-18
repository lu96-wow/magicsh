#lang racket

;;; rebuild/magicsh/jobs/notices.rkt
;;;
;;; Asynchronous job notice tracking over an explicit job-runtime.

(require racket/list
         "table.rkt"
         "reap.rkt")

(provide
 make-job-notice-tracker
 job-notice-tracker-sync!
 job-notice-tracker-poll!)

(struct job-notice-tracker (known))

(define (make-job-notice-tracker)
  (job-notice-tracker (make-hasheqv)))

(define (job-notice-tracker-sync! tr jr)
  (define known (job-notice-tracker-known tr))
  (define present (make-hasheqv))
  (when jr
    (for ([j (in-list (runtime-jobs-list jr))])
      (define id (job-id j))
      (hash-set! present id #t)
      (unless (eq? (job-state j) 'done)
        (hash-set! known id (job-state j)))))
  (for ([id (in-list (hash-keys known))])
    (unless (hash-has-key? present id)
      (hash-remove! known id)))
  (void))

(define (job-notice-tracker-poll! tr jr)
  (define known (job-notice-tracker-known tr))
  (cond
    [(not jr) '()]
    [else
     (reap-jobs! jr)
     (define notices '())
     (define present (make-hasheqv))
     (for ([j (in-list (runtime-jobs-list jr))])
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
          (runtime-remove-job! jr id)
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
     notices]))
