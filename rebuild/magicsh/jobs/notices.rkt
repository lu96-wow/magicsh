#lang racket

;;; rebuild/magicsh/jobs/notices.rkt
;;;
;;; Asynchronous job notice tracking over an explicit job-runtime.
;;;
;;; The tracker is an immutable value: sync/poll return a new tracker (and, for
;;; poll, the notices) instead of mutating hidden state.  Only the shared
;;; host-owned job-runtime table is still mutated during reaping/removal.

(require racket/list
         "table.rkt"
         "reap.rkt")

(provide
 make-job-notice-tracker
 job-notice-tracker-sync
 job-notice-tracker-poll
 job-notice-tracker-known)

(struct job-notice-tracker (known) #:transparent)

(define (make-job-notice-tracker)
  (job-notice-tracker (hasheq)))

;; Pure tracker transition: remember running/stopped states for currently
;; present jobs and forget ids that disappeared from the job table.
(define (job-notice-tracker-sync tr jr)
  (define known (job-notice-tracker-known tr))
  (cond
    [(not jr) tr]
    [else
     (define jobs (runtime-jobs-list jr))
     (define present
       (for/fold ([p (hasheq)]) ([j (in-list jobs)])
         (hash-set p (job-id j) #t)))
     (define next
       (for/fold ([k known]) ([j (in-list jobs)])
         (define id (job-id j))
         (if (eq? (job-state j) 'done)
             k
             (hash-set k id (job-state j)))))
     (define pruned
       (for/fold ([k next]) ([id (in-list (hash-keys next))])
         (if (hash-has-key? present id)
             k
             (hash-remove k id))))
     (job-notice-tracker pruned)]))

;; Reap finished jobs, emit notices for newly done/stopped jobs, remove done
;; jobs from the shared job-runtime table, and return (values tracker' notices).
(define (job-notice-tracker-poll tr jr)
  (cond
    [(not jr) (values tr '())]
    [else
     (reap-jobs! jr)
     (define known0 (job-notice-tracker-known tr))
     (define-values (known1 notices-rev present)
       (for/fold ([k known0] [n '()] [p (hasheq)])
                 ([j (in-list (runtime-jobs-list jr))])
         (define id (job-id j))
         (define state (job-state j))
         (define old (hash-ref k id #f))
         (define p* (hash-set p id #t))
         (cond
           [(eq? state 'done)
            (define n* (if (eq? old 'done)
                            n
                            (cons (format "[~a] Done    ~a" id (job-command j)) n)))
            (runtime-remove-job! jr id)
            (values (hash-remove k id) n* p*)]
           [(and old (not (eq? old state)))
            (define n* (if (eq? state 'stopped)
                            (cons (format "[~a] Stopped    ~a" id (job-command j)) n)
                            n))
            (values (hash-set k id state) n* p*)]
           [(not old)
            (values (hash-set k id state) n p*)]
           [else
            (values k n p*)])))
     (define known2
       (for/fold ([k known1]) ([id (in-list (hash-keys known1))])
         (if (hash-has-key? present id)
             k
             (hash-remove k id))))
     (values (job-notice-tracker known2) (reverse notices-rev))]))
