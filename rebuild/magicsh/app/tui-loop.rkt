#lang racket

;;; rebuild/magicsh/app/tui-loop.rkt
;;;
;;; D2 TUI host loop: one-shot input pump + signalfd event sync, surface
;;; update/render, display effect interpretation, raw/cooked lease handoff,
;;; job notices and terminal resize.

(require racket/list
         (prefix-in tui: tui)
         "../env/runtime.rkt"
         "../os/linux/signal.rkt"
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../jobs/table.rkt"
         "../jobs/notices.rkt"
         "../session.rkt"
         "../render/sink.rkt"
         "../ui/display-event.rkt"
         "../ui/display-effect.rkt"
         "../ui/surface.rkt"
         "../ui/frame.rkt"
         "../ui/display-host.rkt"
         "../exec/signals.rkt"
         "input-pump.rkt"
         "effects.rkt")

(provide
 tui-event->display-event
 run-ui-session)

(define (tui-event->display-event ev)
  (cond
    [(tui:key-event? ev)
     (key-press (tui:key-event-key ev) (tui:key-event-mods ev))]
    [(tui:paste-event? ev)
     (text-input (tui:paste-event-text ev))]
    [(tui:resize-event? ev)
     (resize-event (tui:resize-event-rows ev) (tui:resize-event-cols ev))]
    [else #f]))

(define (make-tui-runtime term lease)
  (define (run-command sess source mode)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (eprintf "magicsh: ~a\n" (exn-message e))
            (flush-output (current-error-port))
            (values sess 1))])
      (define-values (sess* status)
        (lease-run! lease
                    (λ ()
                      (define-values (s2 st _fx)
                        (session-run-source sess source))
                      (values s2 st))))
      (with-handlers ([exn? void]) (terminal-update-size! term))
      (values sess* status)))
  (define (run-sexp sess source)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (eprintf "magicsh: ~a\n" (exn-message e))
            (flush-output (current-error-port))
            (values sess 1 '()))])
      (define-values (sess* status vals _fx)
        (lease-run! lease
                    (λ ()
                      (define-values (s2 st vs fx)
                        (session-eval-sexp sess source))
                      (values s2 st vs fx))))
      (with-handlers ([exn? void]) (terminal-update-size! term))
      (values sess* status vals)))
  (make-ui-runtime
   #:run-command run-command
   #:run-sexp run-sexp
   #:write-ops (λ (ops) (write-ops! ops (current-output-port)))
   #:flush (λ () (flush-output (current-output-port)))
   #:query-cursor (λ () (lease-query-cursor! lease))))

(define (run-ui-session term lease session0 surface state0)
  (install-signal-policy!)
  (define runtime (make-tui-runtime term lease))
  (define display-host (default-display-host (current-output-port)))
  (define tracker (make-job-notice-tracker))
  (define sig-wake (signal-monitor-evt))
  (define pump (make-input-pump (λ () (tui:read-event))))
  (define input-wake (input-pump-evt pump))

  (define (session-jr sess)
    (runtime-env-job-runtime (session-runtime-env sess)))

  (define (sync-jobs! sess)
    (job-notice-tracker-sync! tracker (session-jr sess)))

  (define (surface-ctx-for sess)
    (session-surface-ctx sess))

  (define (screen-for state sess rows cols)
    ((surface-render surface)
     state
     (surface-size rows cols)
     (surface-ctx-for sess)))

  (define (current-size)
    (values (terminal-rows term) (terminal-cols term)))

  ;; Apply one event to surface + effects + any resulting terminal resize.
  ;; Returns values state session exit-code-or-#f last-screen.
  (define (process-event state sess ev rows cols last-screen)
    (define-values (state* sess* exit? wrote?)
      (apply-ui-event runtime surface state sess ev))
    (cond
      [exit?
       (values state* sess* exit? last-screen)]
      [else
       ;; A foreground command may have resized the terminal while owning it.
       (when (command-finished-event? ev)
         (with-handlers ([exn? void]) (terminal-update-size! term)))
       (define nr (terminal-rows term))
       (define nc (terminal-cols term))
       (cond
         [(and (not wrote?)
               (or (not (= nr rows)) (not (= nc cols))))
          (process-event state* sess* (resize-event nr nc) nr nc last-screen)]
         [else
          (define last-screen*
            (cond
              [wrote? last-screen]
              [else
               (define scr (screen-for state* sess* nr nc))
               (present-screen! display-host last-screen scr 0 0)
               scr]))
          (values state* sess* #f last-screen*)])]))

  (define (poll-notices state sess rows cols last-screen)
    (define jr (session-jr sess))
    (cond
      [(not jr) (values state sess #f last-screen)]
      [else
       (define lines (job-notice-tracker-poll! tracker jr))
       (cond
         [(null? lines) (values state sess #f last-screen)]
         [else
          (process-event state sess (notice-event lines) rows cols last-screen)])]))

  (define (process-signals!)
    (define events (drain-signal-events!))
    (define shutdown #f)
    (define chld? #f)
    (for ([ev (in-list events)])
      (case (signal-event-name ev)
        [(chld) (set! chld? #t)]
        [(term hup)
         (unless shutdown
           (set! shutdown (+ 128 (signal-event-number ev))))]
        [(int quit) (void)]
        [else (void)]))
    (values shutdown chld?))

  ;; Initial paint.
  (define-values (r0 c0) (current-size))
  (define last0 (screen-for state0 session0 r0 c0))
  (present-screen! display-host #f last0 0 0)
  (sync-jobs! session0)

  (define (finish! state sess code)
    (input-pump-stop! pump)
    (sync-jobs! sess)
    (with-handlers ([exn? void]) (session-hup-jobs! sess))
    code)

  (define (loop state sess rows cols need-reap? last-screen)
    (arm-reader!)
    (define ready (sync input-wake sig-wake))
    (cond
      [(eq? ready 'signal)
       (define-values (shutdown chld?) (process-signals!))
       (cond
         [shutdown (finish! state sess shutdown)]
         [else
          (define need-reap?* (or need-reap? chld?))
          (cond
            [need-reap?*
             (define-values (state* sess* exit? last*)
               (poll-notices state sess rows cols last-screen))
             (if exit?
                 (finish! state* sess* exit?)
                 (loop state* sess* rows cols #f last*))]
            [else (loop state sess rows cols #f last-screen)])])]
      [else
       (define ev (input-pump-take! pump))
       (define dev (tui-event->display-event ev))
       (cond
         [(not dev)
          (loop state sess rows cols need-reap? last-screen)]
         [else
          (define rows* (if (resize-event? dev)
                            (resize-event-rows dev)
                            rows))
          (define cols* (if (resize-event? dev)
                            (resize-event-cols dev)
                            cols))
          (define-values (state* sess* exit? last*)
            (process-event state sess dev rows* cols* last-screen))
          (sync-jobs! sess*)
          (cond
            [exit? (finish! state* sess* exit?)]
            [else (loop state* sess* rows* cols* #t last*)])])]))

  (define (arm-reader!) (input-pump-arm! pump))

  (with-handlers
      ([shell-signaled?
        (λ (e)
          (finish! state0 session0 (+ 128 (shell-signaled-signal e))))])
    (loop state0 session0 r0 c0 #t last0)))
