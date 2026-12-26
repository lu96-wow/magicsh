#lang racket

;;; magicsh/jobs/operations.rkt
;;;
;;; foreground/background/wait/signal job-control operations over the explicit
;;; job-runtime and process-ops capability bundle.

(require racket/list
         "table.rkt"
         "reap.rkt"
         "../os/process-ops.rkt"
         "../os/signals.rkt"
         "../os/linux/process.rkt"
         "../os/linux/signal.rkt")

(provide
 runtime-hup-all-jobs!
 runtime-fg! runtime-bg! runtime-wait-job! runtime-signal-job!)

(define (require-ops who ops)
  (unless (process-ops? ops)
    (error who "current host has no OS process backend"))
  ops)

;; On shell exit, send SIGHUP (plus SIGCONT for stopped jobs) to live jobs.
(define (runtime-hup-all-jobs! jr ops)
  (reap-jobs! jr)
  (for ([j (in-list (runtime-jobs-list jr))]
        #:when (not (eq? (job-state j) 'done)))
    (define pgid (job-pgid j))
    (when (and pgid (> pgid 0))
      ((process-ops-send-signal-pgrp! ops) pgid SIGHUP)
      ((process-ops-send-signal-pgrp! ops) pgid SIGCONT)))
  (void))

;; ── fg / bg / wait / signal ───────────────────────────────────────────

(define (runtime-fg! jr job ops)
  (require-ops 'runtime-fg! ops)
  (define pids (job-pids job))
  (when (null? pids)
    (error 'runtime-fg! "job ~a has no live processes" (job-id job)))
  (when (eq? (job-state job) 'stopped)
    (when (job-pgid job)
      ((process-ops-tcsetpgrp! ops) 0 (job-pgid job)))
    ((process-ops-send-signal-pgrp! ops) (job-pgid job) SIGCONT))
  (define-values (statuses stopped-pids)
    ((process-ops-wait-foreground! ops) pids (job-pgid job)))
  (cond
    [(pair? stopped-pids)
     (define stop-status
       (let ([st (hash-ref statuses (car stopped-pids) 0)])
         (if (>= st 128) st (+ 128 SIGTSTP))))
     (define j* (new-job (job-id job) (job-pgid job) (reverse stopped-pids)
                         (job-command job) 'stopped stop-status))
     (runtime-put-job! jr j*)
     (values stop-status j*)]
    [else
     (define last-pid (last pids))
     (define status (hash-ref statuses last-pid 1))
     (runtime-remove-job! jr (job-id job))
     (values status #f)]))

(define (runtime-bg! jr job ops)
  (require-ops 'runtime-bg! ops)
  (when (eq? (job-state job) 'done)
    (error 'runtime-bg! "job ~a has already finished" (job-id job)))
  (when (eq? (job-state job) 'stopped)
    ((process-ops-send-signal-pgrp! ops) (job-pgid job) SIGCONT)
    (define j* (new-job (job-id job) (job-pgid job) (job-pids job)
                        (job-command job) 'running (job-status job)))
    (runtime-put-job! jr j*)
    j*)
  (or (runtime-job jr (job-id job)) job))

(define (runtime-wait-job! jr job-id ops)
  (require-ops 'runtime-wait-job! ops)
  ((process-ops-install-signals! ops))
  (let loop ()
    (define j (runtime-job jr job-id))
    (cond
      [(not j) (values 0 #f)]
      [else
       (reap-jobs! jr)
       (define j2 (runtime-job jr job-id))
       (cond
         [(not j2) (values 0 #f)]
         [(eq? (job-state j2) 'done)
          (define st (job-status j2))
          (runtime-remove-job! jr job-id)
          (values st #f)]
         [(eq? (job-state j2) 'stopped)
          (values (job-status j2) j2)]
         [else
          (define events ((process-ops-wait-signal-events! ops)))
          (define table (current-trap-table))
          (define interrupted-signo #f)
          (for ([ev (in-list events)])
            (define signo (signal-event-number ev))
            (define action (signal-event-trap-action table ev))
            (cond
              [(eq? action 'ignore) (void)]
              [(and (pair? action) (eq? (car action) 'command))
               ;; POSIX wait is interruptible by a trapped signal: queue the
               ;; event so run-comp can execute the trap action after the wait
               ;; builtin returns, and report 128+signo now.
               (queue-signal-event! ev)
               (unless interrupted-signo
                 (set! interrupted-signo signo))]
              [else
               (cond
                 [(or (= signo SIGTERM) (= signo SIGHUP)
                      (= signo SIGUSR1) (= signo SIGUSR2)
                      (= signo SIGINT) (= signo SIGQUIT))
                  (raise-shell-default-signal! signo)]
                 [else (void)])]))
          (cond
            [interrupted-signo (values (+ 128 interrupted-signo) j2)]
            [else (loop)])])])))

(define (runtime-signal-job! jr job sig ops)
  (require-ops 'runtime-signal-job! ops)
  (define pgid (job-pgid job))
  (define ok
    (if (and pgid (> pgid 0))
        ((process-ops-send-signal-pgrp! ops) pgid sig)
        (andmap (λ (pid) ((process-ops-send-signal! ops) pid sig))
                (job-pids job))))
  (cond
    [(= sig SIGCONT)
     (define j* (new-job (job-id job) pgid (job-pids job)
                         (job-command job) 'running (job-status job)))
     (runtime-put-job! jr j*)]
    [(or (= sig SIGSTOP) (= sig SIGTSTP))
     (define j* (new-job (job-id job) pgid (job-pids job)
                         (job-command job) 'stopped (+ 128 sig)))
     (runtime-put-job! jr j*)]
    [else (void)])
  ok)
