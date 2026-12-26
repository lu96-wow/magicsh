#lang racket

;;; magicsh/exec/foreground.rkt - shell foreground process-group waiting policy
;;;
;;; Responsibility:
;;;   * give the controlling tty to the foreground job's process group
;;;   * wait for job processes by consuming shell signals from signalfd
;;;   * classify events against the active trap table:
;;;       - trapped: queue the event for the enclosing run-comp safe point
;;;       - ignored: drop it
;;;       - default: forward SIGINT/SIGQUIT to the foreground job group
;;;         (terminal signal can race the tcsetpgrp handoff), HUP+CONT the
;;;         job group on TERM/HUP, then raise the shell default-signal error
;;;   * restore the shell's process group afterwards

(require "../os/linux/fd.rkt"
         "../os/linux/signal.rkt"
         "../os/linux/process.rkt"
         "../os/linux/child-manager.rkt"
         "../os/signals.rkt")

(provide wait-pids-foreground!)

;; Wait for pids, giving the controlling tty to pgid first and restoring the
;; shell's pgroup afterwards. Returns (values statuses stopped-pids), where
;; statuses maps pid -> shell-style status and stopped-pids lists processes
;; that are now stopped (left alive for job control).
(define (wait-pids-foreground! pids pgid)
  (install-signal-policy!)
  (define self (current-pgrp))
  (define tty? (tty-fd? 0))
  (when (and pgid tty?)
    (tcsetpgrp! 0 pgid))
  (define mgr default-child-manager)
  (define statuses (make-hasheqv))
  (define stopped-rev '())
  (define (handle-signal-events! events)
    (define table (current-trap-table))
    (for ([ev (in-list events)])
      (define signo (signal-event-number ev))
      (define action (signal-event-trap-action table ev))
      (cond
        [(eq? action 'ignore) (void)]
        [(and (pair? action) (eq? (car action) 'command))
         ;; POSIX: remember the trapped signal and keep waiting for the
         ;; foreground job; run-comp executes the action at the command
         ;; boundary after the job finishes.  Do not forward it to the job
         ;; group: an explicit kill to the shell must not kill the foreground
         ;; job.
         (queue-signal-event! ev)]
        [else
         (cond
           [(or (= signo SIGTERM) (= signo SIGHUP))
            (when pgid
              (send-signal-pgrp! pgid SIGHUP)
              (send-signal-pgrp! pgid SIGCONT))
            (raise-shell-default-signal! signo)]
           [(or (= signo SIGINT) (= signo SIGQUIT))
            ;; A terminal signal meant for the foreground job may race the
            ;; tcsetpgrp handoff; forward it to the job group and keep waiting
            ;; for the job's actual status.
            (if pgid
                (send-signal-pgrp! pgid signo)
                (raise-shell-default-signal! signo))]
           [(or (= signo SIGUSR1) (= signo SIGUSR2))
            (raise-shell-default-signal! signo)]
           [else (void)])])))
  (define (scan! remaining)
    (define still '())
    (for ([pid (in-list remaining)])
      (define-values (kind val)
        (child-manager-wait-pid! mgr pid (bitwise-ior WNOHANG WUNTRACED)))
      (case kind
        [(running continued)
         (set! still (cons pid still))]
        [(stopped)
         (hash-set! statuses pid (+ 128 val))
         (set! stopped-rev (cons pid stopped-rev))]
        [(exited)
         (hash-set! statuses pid val)]
        [(signaled)
         (hash-set! statuses pid (+ 128 val))]
        [else
         (hash-set! statuses pid 1)]))
    (reverse still))
  (dynamic-wind
    void
    (λ ()
      (let loop ([remaining pids])
        (define still (scan! remaining))
        (unless (null? still)
          ;; Normal path is event-driven on signalfd.  A 5-minute watchdog
          ;; timeout is only a last-resort defense: if a SIGCHLD invariant is
          ;; ever broken, rescan waitpid instead of hanging forever.
          (define ready
            (sync/timeout (/ shell-watchdog-interval-ms 1000.0)
                          (signal-monitor-evt)))
          (when ready
            (handle-signal-events! (drain-signal-events!)))
          (loop still)))
      ;; The child may exit in the same window a final signal is delivered.
      ;; Drain once more after completion so pending trapped/default signals
      ;; are not stranded in signalfd.
      (handle-signal-events! (drain-signal-events!)))
    (λ ()
      (when (and pgid tty?)
        (tcsetpgrp! 0 self))))
  (values statuses (reverse stopped-rev)))
