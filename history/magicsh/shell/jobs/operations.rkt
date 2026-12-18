#lang racket

;;; magicsh - foreground/background/wait/signal job-control operations

(require racket/list
         "table.rkt"
         "reap.rkt"
         "../foreground.rkt"
         "../signals.rkt"
         "../../os/linux/process.rkt"
         "../../os/linux/signal.rkt")

(provide
 runtime-hup-all-jobs!
 runtime-fg! runtime-bg! runtime-wait-job! runtime-signal-job!)


;; On shell exit, send SIGHUP (plus SIGCONT for stopped jobs) to live jobs.
(define (runtime-hup-all-jobs! rt)
  (reap-jobs! rt)
  (for ([j (in-list (runtime-jobs-list rt))]
        #:when (not (eq? (job-state j) 'done)))
    (define pgid (job-pgid j))
    (when (and pgid (> pgid 0))
      (send-signal-pgrp! pgid SIGHUP)
      (send-signal-pgrp! pgid SIGCONT)))
  (void))

;; ── fg / bg / wait / signal ───────────────────────────────────────────

(define (runtime-fg! rt job)
  (define pids (job-pids job))
  (when (null? pids)
    (error 'runtime-fg! "job ~a has no live processes" (job-id job)))
  (when (eq? (job-state job) 'stopped)
    ;; Give the tty to the job before resuming it, like a shell should.
    (when (job-pgid job)
      (tcsetpgrp! 0 (job-pgid job)))
    (send-signal-pgrp! (job-pgid job) SIGCONT))
  (define-values (statuses stopped-pids)
    (wait-pids-foreground! pids (job-pgid job)))
  (cond
    [(pair? stopped-pids)
     (define stop-status
       (let ([st (hash-ref statuses (car stopped-pids) 0)])
         (if (>= st 128) st (+ 128 SIGTSTP))))
     ;; keep only stopped processes; finished ones have been reaped
     (define j* (new-job (job-id job) (job-pgid job) (reverse stopped-pids)
                     (job-command job) 'stopped stop-status))
     (runtime-put-job! rt j*)
     (values stop-status j*)]
    [else
     (define last-pid (last pids))
     (define status (hash-ref statuses last-pid 1))
     (runtime-remove-job! rt (job-id job))
     (values status #f)]))

(define (runtime-bg! rt job)
  (when (eq? (job-state job) 'done)
    (error 'runtime-bg! "job ~a has already finished" (job-id job)))
  (when (eq? (job-state job) 'stopped)
    (send-signal-pgrp! (job-pgid job) SIGCONT)
    (define j* (new-job (job-id job) (job-pgid job) (job-pids job)
                    (job-command job) 'running (job-status job)))
    (runtime-put-job! rt j*)
    j*)
  (or (runtime-job rt (job-id job)) job))

(define (runtime-wait-job! rt job-id)
  (install-signal-policy!)
  (let loop ()
    (define j (runtime-job rt job-id))
    (cond
      [(not j) (values 0 #f)]
      [else
       (reap-jobs! rt)
       (define j2 (runtime-job rt job-id))
       (cond
         [(not j2) (values 0 #f)]
         [(eq? (job-state j2) 'done)
          (define st (job-status j2))
          (runtime-remove-job! rt job-id)
          (values st #f)]
         [(eq? (job-state j2) 'stopped)
          ;; Do not block forever on a stopped job; report stopped status.
          (values (job-status j2) j2)]
         [else
          ;; Event-driven wait: SIGCHLD arrives through the shell signalfd
          ;; instead of sleep-polling the job table.
          (define events (wait-signal-events!))
          (for ([ev (in-list events)])
            (case (signal-event-name ev)
              [(term hup)
               (raise (shell-signaled "shell terminated by signal" (current-continuation-marks) (signal-event-number ev)))]
              [(int quit)
               (raise (shell-interrupted "shell interrupted by signal" (current-continuation-marks) (signal-event-number ev)))]
              [else (void)]))
          (loop)])])))

(define (runtime-signal-job! rt job sig)
  (define pgid (job-pgid job))
  (define ok
    (if (and pgid (> pgid 0))
        (send-signal-pgrp! pgid sig)
        (andmap (λ (pid) (send-signal! pid sig)) (job-pids job))))
  (cond
    [(= sig SIGCONT)
     (define j* (new-job (job-id job) pgid (job-pids job)
                         (job-command job) 'running (job-status job)))
     (runtime-put-job! rt j*)]
    [(or (= sig SIGSTOP) (= sig SIGTSTP))
     (define j* (new-job (job-id job) pgid (job-pids job)
                         (job-command job) 'stopped (+ 128 sig)))
     (runtime-put-job! rt j*)]
    [else (void)])
  ok)
