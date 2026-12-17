#lang racket

;;; magicsh - REPL session event loop (input pump + signalfd + job notices)

(require (only-in tui read-event resize-event?)
         "../repl/state.rkt"
         "../repl/effects.rkt"
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../os/linux/signal.rkt"
         "effects.rkt"
         "input-pump.rkt"
         "job-notices.rkt")

(provide run-repl-session)

(define (run-repl-session term lease rt sexp-eval)
  (define job-tracker (make-job-notice-tracker))

  (define (sync-known-jobs!)
    (job-notice-tracker-sync! job-tracker))

  (define (poll-job-notices!)
    (job-notice-tracker-poll! job-tracker))

  (define-values (ok r c) (lease-query-cursor! lease))
  (define state0
    (make-repl-state (terminal-rows term) (terminal-cols term)
                     (if ok r 0) (if ok c 0)
                     #:prompt "magicsh$ "))
  (define-values (state start-fx) (repl-start state0))
  (define-values (state1 start-code)
    (interpret-effects state start-fx lease term sexp-eval))
  (if start-code
      start-code
      (let ()
        (sync-known-jobs!)
        ;; Input is read by one green thread on demand (blocking tui
        ;; read-event).  Main loop waits on either a ready input event or the
        ;; shell signalfd via Racket sync -- event driven, no timeout polling.
        ;; One-shot arming in input-pump guarantees no read is in flight while
        ;; a foreground child owns the tty.
        (define pump (make-input-pump read-event))
        (define need-reap? #f)
        (define state state1)
        (define input-wake (input-pump-evt pump))
        (define sig-wake (signal-monitor-evt))

        (define (arm-reader!)
          (input-pump-arm! pump))

        (define (finish! code)
          (input-pump-stop! pump)
          code)

        (define (process-signals!)
          ;; drain signalfd; return shutdown exit code or #f
          (define events (drain-signal-events!))
          (define shutdown #f)
          (for ([ev (in-list events)])
            (case (signal-event-name ev)
              [(chld) (set! need-reap? #t)]
              [(term hup)
               (unless shutdown
                 (set! shutdown (+ 128 (signal-event-number ev))))]
              [(int quit)
               ;; While editing, blocked terminal signals are ignored;
               ;; Ctrl+C/Ctrl+\ arrive as raw key events in raw mode.
               (void)]
              [else (void)]))
          shutdown)

        (define (handle-pending-reaps!)
          (cond
            [(not need-reap?) #f]
            [else
             (set! need-reap? #f)
             (let ([notices (poll-job-notices!)])
               (cond
                 [(null? notices) #f]
                 [else
                  (let-values ([(st2 fx)
                                (repl-handle-event state (job-notice-event notices))])
                    (define-values (st3 code)
                      (interpret-effects st2 fx lease term sexp-eval))
                    (cond
                      [code code]
                      [else
                       (set! state st3)
                       (sync-known-jobs!)
                       #f]))]))]))

        (define (loop)
          (define pending-code (handle-pending-reaps!))
          (cond
            [pending-code (finish! pending-code)]
            [else
             (arm-reader!)
             (define ready (sync input-wake sig-wake))
             (cond
               [(eq? ready 'signal)
                (define code (process-signals!))
                (if code (finish! code) (loop))]
               [else
                (let ([ev (input-pump-take! pump)])
                  (when (resize-event? ev)
                    (terminal-update-size! term))
                  (define-values (st2 fx) (repl-handle-event state ev))
                  (define-values (st3 code)
                    (interpret-effects st2 fx lease term sexp-eval))
                  (cond
                    [code (finish! code)]
                    [else
                     (set! state st3)
                     (sync-known-jobs!)
                     ;; A foreground wait may have consumed a SIGCHLD that
                     ;; belonged to a background job; reaping once per wake
                     ;; is O(number of jobs), not a polling loop.
                     (set! need-reap? #t)
                     (loop)]))])]))

        (loop))))

