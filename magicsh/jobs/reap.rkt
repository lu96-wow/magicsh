#lang racket

;;; magicsh/jobs/reap.rkt - nonblocking job reaping via waitpid

(require racket/list
         "table.rkt"
         "../os/linux/process.rkt"
         "../os/linux/child-manager.rkt")

(provide poll-job! reap-jobs!)

(define (poll-job! jr job)
  (if (eq? (job-state job) 'done)
      job
      (let ([all-pids (job-pids job)])
      (let loop ([pids all-pids]
                 [remaining '()]
                 [last-status (job-status job)]
                 [stopped-signal #f])
        (if (null? pids)
            (let ([remaining* (reverse remaining)])
              (cond
                [(null? remaining*)
                 ;; Keep the original pids on finished jobs so `wait PID`
                 ;; can still resolve an already-reaped job before pruning.
                 (define j (new-job (job-id job) (job-pgid job) all-pids
                                    (job-command job) 'done last-status))
                 (runtime-put-job! jr j)]
                [stopped-signal
                 (define j (new-job (job-id job) (job-pgid job) remaining*
                                    (job-command job) 'stopped
                                    (+ 128 stopped-signal)))
                 (runtime-put-job! jr j)]
                [else
                 (define j (new-job (job-id job) (job-pgid job) remaining*
                                    (job-command job) (job-state job) last-status))
                 (if (equal? j job) job (runtime-put-job! jr j))]))
            (let ()
              (define pid (car pids))
              (define-values (kind val)
                (child-manager-wait-pid! default-child-manager pid
                                         (bitwise-ior WNOHANG WUNTRACED)))
              (case kind
                [(running continued)
                 (loop (cdr pids) (cons pid remaining) last-status stopped-signal)]
                [(stopped)
                 (loop (cdr pids) (cons pid remaining)
                       (+ 128 val) (or stopped-signal val))]
                [(exited)
                 (loop (cdr pids) remaining val stopped-signal)]
                [(signaled)
                 (loop (cdr pids) remaining (+ 128 val) stopped-signal)]
                [else
                 (loop (cdr pids) remaining last-status stopped-signal)])))))))

(define (reap-jobs! jr)
  (for ([j (in-list (runtime-jobs-list jr))])
    (when (not (eq? (job-state j) 'done))
      (poll-job! jr j)))
  (runtime-jobs-list jr))
