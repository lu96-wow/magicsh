#lang racket

;;; magicsh/exec/signal-trap.rkt
;;;
;;; Cooperative, safe-point shell signal trap dispatch.
;;;
;;; Signals are always received through the Linux signalfd policy
;;; (os/linux/signal.rkt), never through Racket signal handlers or exn:break.
;;; Waiting primitives (foreground wait, job wait) classify received events
;;; against the active trap table and queue trapped events into the current
;;; computation inbox instead of raising.  run-comp drains that inbox and, when
;;; the active ctx has signal trap actions, polls signalfd at the computation
;;; boundary.  Trap actions run synchronously in the current sh-ctx through the
;;; context source-runner, preserving $? unless the action exits.

(require "../posix/state.rkt"
         "../posix/traps.rkt"
         "../os/process-ops.rkt"
         "../os/signals.rkt"
         "../os/linux/signal.rkt"
         "context.rkt"
         "control.rkt"
         "io.rkt"
         "host.rkt")

(provide
 run-pending-signal-traps
 run-trap-action)

;; Run one shell trap action in CTX.  The action sees the current $?; when it
;; completes normally $? is restored to its pre-trap value (POSIX).  A shell
;; `exit` inside the action propagates as shell-exit and is not swallowed.
(define (run-trap-action ctx action)
  (define saved-status (sh-ctx-status ctx))
  (define-values (ctx* _status)
    ;; Shell control-flow/signal exceptions propagate unchanged; ordinary
    ;; trap-action failures are reported like normal shell command errors and
    ;; do not abort the enclosing script.
    (with-handlers
        ([shell-exit? (λ (e) (raise e))]
         [shell-break? (λ (e) (raise e))]
         [shell-continue? (λ (e) (raise e))]
         [shell-return? (λ (e) (raise e))]
         [shell-subshell-signaled? (λ (e) (raise e))]
         [shell-signaled? (λ (e) (raise e))]
         [shell-interrupted? (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (io-write-err (sh-ctx-io ctx)
                          (format "magicsh: trap action: ~a\n"
                                  (exn-message e)))
            (values ctx 2))])
      (sh-ctx-eval-source ctx action)))
  (sh-ctx-with-status ctx* saved-status))

;; Drain queued trap events plus (when signal traps are active) one
;; nonblocking signalfd poll, then execute trapped actions in order.  Returns
;; ctx' with action side effects applied and original status preserved.
(define (run-pending-signal-traps ctx)
  (define rt (sh-ctx-runtime ctx))
  (define table (runtime-env-traps rt))
  (define inbox-events (drain-signal-inbox!))
  (define has-signal-traps? (trap-table-has-signal-actions? table))
  (define ops (host-process-ops (sh-ctx-host ctx)))
  ;; Only poll signalfd once this ctx actually has signal traps.  Trap-free
  ;; scripts therefore pay no extra syscalls and do not install the signal
  ;; policy as a side effect of ordinary builtins.
  (define polled
    (if (and has-signal-traps? (process-ops? ops))
        ((process-ops-drain-signal-events! ops))
        '()))
  (define events (append inbox-events polled))
  (cond
    [(null? events) ctx]
    [else
     (let loop ([evs events] [ctx ctx])
       (cond
         [(null? evs) ctx]
         [else
          (define ev (car evs))
          (define signo (signal-event-number ev))
          ;; Re-read the table on every event: an earlier trap action may have
          ;; changed/reset a trap entry.
          (define action
            (signal-event-trap-action (runtime-env-traps (sh-ctx-runtime ctx))
                                      ev))
          (cond
            [(eq? action 'ignore)
             (loop (cdr evs) ctx)]
            [(and (pair? action) (eq? (car action) 'command))
             (define ctx* (run-trap-action ctx (cdr action)))
             (loop (cdr evs) ctx*)]
            [(trap-trappable-number? signo)
             ;; Default behavior for a managed signal (not trapped/ignored).
             (raise-shell-default-signal! signo)]
            [else
             ;; SIGCHLD and other internal signals are left to waitpid/reaper.
             (loop (cdr evs) ctx)])]))]))
