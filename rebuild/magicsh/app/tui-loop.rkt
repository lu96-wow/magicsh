#lang racket

;;; rebuild/magicsh/app/tui-loop.rkt
;;;
;;; TUI host loop for the functional UI API:
;;;   * read terminal events and call domain APIs (ui-handle-key/paste/resize/notice)
;;;   * synthesize resize when a foreground command changed terminal size
;;;   * render pure screen via ui-render and present via frame diff/sink
;;;   * forward SIGTERM/SIGHUP shutdown and SIGCHLD job notices
;;;   * release/restore the terminal lease through injected capabilities

(require racket/list
         (prefix-in tui: tui)
         "../env/runtime.rkt"
         "../os/linux/signal.rkt"
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../jobs/table.rkt"
         "../jobs/notices.rkt"
         "../session.rkt"
         "../ui/state.rkt"
         "../ui/context.rkt"
         "../ui/controller.rkt"
         "../ui/default-view.rkt"
         "../ui/geometry.rkt"
         "../render/host.rkt"
         "../exec/signals.rkt"
         "input-pump.rkt"
         "signal-support.rkt"
         "session-capabilities.rkt")

(provide run-tui-loop)

(define (run-tui-loop term lease session0 profile state0)
  (install-signal-policy!)
  (define display-host (default-display-host (current-output-port)))
  (define redraw? (box #f))
  (define capabilities (make-session-capabilities lease term display-host redraw?))
  (define ctx0 (make-ui-context session0 profile capabilities))
  (define tracker (make-job-notice-tracker))
  (define sig-wake (signal-monitor-evt))
  (define pump (make-input-pump (λ () (tui:read-event))))
  (define input-wake (input-pump-evt pump))
  (define active-session (box session0))

  (define (session-jr sess)
    (runtime-env-job-runtime (session-runtime-env sess)))

  (define (sync-jobs! sess)
    (job-notice-tracker-sync! tracker (session-jr sess)))

  (define (poll-notice-lines! sess)
    (define jr (session-jr sess))
    (if jr (job-notice-tracker-poll! tracker jr) '()))

  (define (render-and-present! state ctx rows cols last-screen force-redraw?)
    (define screen (ui-render state ctx))
    (define old
      (if (or force-redraw?
              (unbox redraw?)
              (not last-screen)
              (not (= (screen-width last-screen) cols))
              (not (= (screen-height last-screen) rows)))
          #f
          last-screen))
    (set-box! redraw? #f)
    (present-screen! display-host old screen 0 0)
    screen)

  (define (finish! code sess)
    (input-pump-stop! pump)
    (sync-jobs! sess)
    (with-handlers ([exn? void]) (session-hup-jobs! sess))
    code)

  (define (current-size)
    (values (terminal-rows term) (terminal-cols term)))

  ;; Normalize state geometry if a foreground command or SIGWINCH resized tty.
  (define (sync-size! state rows cols last-screen)
    (define-values (nr nc) (current-size))
    (cond
      [(and (= nr rows) (= nc cols))
       (values state rows cols last-screen)]
      [else
       (values (ui-resize state nr nc) nr nc #f)]))

  (define (finish-action state ctx exit-code rows cols last-screen)
    (cond
      [exit-code
       (values state ctx (finish! exit-code (ui-context-session ctx)) last-screen)]
      [else
       (sync-jobs! (ui-context-session ctx))
       (define-values (state* rows* cols* last*)
         (sync-size! state rows cols last-screen))
       (define screen
         (render-and-present! state* ctx rows* cols* last* #f))
       (values state* ctx #f screen)]))

  (define-values (r0 c0) (current-size))
  (define last0 (ui-render state0 ctx0))
  (present-screen! display-host #f last0 0 0)
  (sync-jobs! session0)

  (define (loop state ctx rows cols need-reap? last-screen)
    (set-box! active-session (ui-context-session ctx))
    (input-pump-arm! pump)
    (define ready (sync input-wake sig-wake))
    (cond
      [(eq? ready 'signal)
       (define-values (shutdown chld?) (drain-shell-signals!))
       (cond
         [shutdown
          (finish! shutdown (ui-context-session ctx))]
         [else
          (define reap? (or need-reap? chld?))
          (define lines (if reap? (poll-notice-lines! (ui-context-session ctx)) '()))
          (define state* (if (null? lines) state (ui-notice state lines)))
          (define screen
            (render-and-present! state* ctx rows cols last-screen #f))
          (loop state* ctx rows cols #f screen)])]
      [else
       (define ev (input-pump-take! pump))
       (cond
         [(tui:key-event? ev)
          (define-values (state1 ctx1 exit1)
            (ui-handle-key state ctx
                           (tui:key-event-key ev)
                           (tui:key-event-mods ev)))
          (define-values (state2 ctx2 exit2 last2)
            (finish-action state1 ctx1 exit1 rows cols last-screen))
          (if exit2
              exit2
              (loop state2 ctx2 rows cols #t last2))]
         [(tui:paste-event? ev)
          (define-values (state1 ctx1 exit1)
            (ui-handle-paste state ctx (tui:paste-event-text ev)))
          (define-values (state2 ctx2 exit2 last2)
            (finish-action state1 ctx1 exit1 rows cols last-screen))
          (if exit2
              exit2
              (loop state2 ctx2 rows cols #t last2))]
         [(tui:resize-event? ev)
          (with-handlers ([exn? void]) (terminal-update-size! term))
          (define rows* (tui:resize-event-rows ev))
          (define cols* (tui:resize-event-cols ev))
          (define state* (ui-resize state rows* cols*))
          (define screen
            (render-and-present! state* ctx rows* cols* last-screen #f))
          (loop state* ctx rows* cols* #t screen)]
         [else
          (loop state ctx rows cols need-reap? last-screen)])]))

  (with-handlers
      ([shell-signaled?
        (λ (e)
          (finish! (+ 128 (shell-signaled-signal e))
                   (unbox active-session)))])
    (loop state0 ctx0 r0 c0 #t last0)))
