#lang racket

;;; magicsh/app/tui-loop.rkt
;;;
;;; TUI host loop for the functional UI API:
;;;   * read tui events from the selected input source and call domain APIs
;;;     (ui-handle-key/paste/resize/notice); the default source is the keyboard,
;;;     but tests/demos may inject an equivalent event-producing procedure
;;;   * synthesize resize when a foreground command changed terminal size
;;;   * render pure screen via ui-render and present via frame diff/sink
;;;   * forward SIGTERM/SIGHUP shutdown and SIGCHLD job notices
;;;   * release/restore the terminal lease through injected capabilities
;;;
;;; The loop threads immutable values explicitly: ui-state, ui-context, job
;;; notice tracker, mask-warning flag and screen.  The only local box is the
;;; redraw side-channel consumed by terminal-control capabilities.

(require racket/list
         racket/string
         (prefix-in tui: tui)
         "../env/runtime.rkt"
         "../os/linux/signal.rkt"
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../jobs/table.rkt"
         "../jobs/notices.rkt"
         "../session.rkt"
         "../ui/core/state.rkt"
         "../ui/core/context.rkt"
         "../ui/core/controller.rkt"
         "../ui/core/input-view.rkt"
         "../ui/core/stack.rkt"
         "../ui/core/window.rkt"
         "../ui/apps/docs.rkt"
         "../ui/apps/completion.rkt"
         "../ui/render/default-view.rkt"
         "../ui/render/geometry.rkt"
         "../output/host.rkt"
         "../os/signals.rkt"
         "input-pump.rkt"
         "signal-support.rkt"
         "session-capabilities.rkt")

(provide run-tui-loop)

(define (run-tui-loop term lease session0 profile state0
                      #:read-event [read-event (λ () (tui:read-event))])
  (install-signal-policy!)
  (define display-host (default-display-host (current-output-port)))
  (define redraw? (box #f))
  (define capabilities (make-session-capabilities lease term display-host redraw?))
  (define ctx0 (make-ui-context session0 profile capabilities))
  (define sig-wake (signal-monitor-evt))
  (define pump (make-input-pump read-event))
  (define input-wake (input-pump-evt pump))
  (define docs-wake ((ui-capabilities-docs-ready capabilities)))

  (define (session-jr sess)
    (runtime-env-job-runtime (session-runtime-env sess)))

  (define (sync-jobs tracker sess)
    (job-notice-tracker-sync tracker (session-jr sess)))

  (define (poll-notice-lines tracker sess)
    (define jr (session-jr sess))
    (if jr
        (job-notice-tracker-poll tracker jr)
        (values tracker '())))

  ;; Blank rows between the live input content and the top of the bottom dock
  ;; are part of the input window, not command history.  On enlargement the
  ;; terminal can expose stale rows there, so clear that whole band explicitly.
  (define (input-gap-blank-rows state rows)
    (define layout (ui-state-layout state))
    (define il (layout-input (ui-state-input state)))
    (define start (+ (input-layout-top-row il)
                     (input-layout-visible-height il)))
    (define dock-top (rect-y (bottom-layout-stack-rect layout)))
    (define end (min rows (max 0 dock-top)))
    (for/list ([r (in-range (max 0 start) (max 0 end))])
      r))

  (define (render-and-present! state ctx rows cols last-screen force-redraw?)
    (define screen (ui-render state ctx))
    (define redraw-all? (or force-redraw? (unbox redraw?)))
    (set-box! redraw? #f)
    (cond
      ;; A size change invalidates the old screen geometry but not the fact
      ;; that old non-empty rows were drawn by us: clear/repaint the union of
      ;; old and new UI rows, and on enlargement explicitly clear the blank
      ;; band from below the input content to the bottom-dock top.
      [(and last-screen
            (or (not (= (screen-width last-screen) cols))
                (not (= (screen-height last-screen) rows))))
       (define enlarged?
         (or (> (screen-width screen) (screen-width last-screen))
             (> (screen-height screen) (screen-height last-screen))))
       (define extra-rows
         (if enlarged?
             (input-gap-blank-rows state (screen-height screen))
             '()))
       (present-resize! display-host last-screen screen 0 0
                        #:extra-clear-rows extra-rows)]
      [else
       (define old
         (if (or redraw-all? (not last-screen))
             #f
             last-screen))
       (present-screen! display-host old screen 0 0)])
    screen)

  ;; Exit cleanup: clear transient bottom windows (docs/completion/notices)
  ;; from the physical screen, then put the cursor just below the submitted
  ;; input line.  Rows outside UI windows and the command line itself are left
  ;; alone, preserving main-screen output/history.
  (define (clear-transient-windows! state last-screen)
    (when last-screen
      (define layout (ui-state-layout state))
      (define h (screen-height last-screen))
      (define w (screen-width last-screen))
      (define rows
        (append*
         (for/list ([win (in-list (bottom-stack-visible-windows
                                   (ui-state-stack state)))]
                    #:do [(define rect
                            (bottom-layout-window-rect layout (window-id win)))]
                    #:when rect)
           (for/list ([r (in-range (rect-y rect) (rect-bottom rect))]
                      #:when (and (>= r 0) (< r h)))
             r))))
      (when (pair? rows)
        (define iv (ui-state-input state))
        (define tp (input-layout-cursor-terminal (layout-input iv)))
        (define target-row
          (max 0 (min (sub1 h) (add1 (terminal-point-row tp)))))
        (define target-col
          (max 0 (min (sub1 w) (input-view-anchor-col iv))))
        (clear-rows! display-host rows target-row target-col 0 0))))

  (define (finish! code sess state last-screen)
    (input-pump-stop! pump)
    (with-handlers ([exn? void])
      (clear-transient-windows! state last-screen))
    (with-handlers ([exn? void]) ((ui-capabilities-docs-stop capabilities)))
    (with-handlers ([exn? void]) (session-hup-jobs! sess))
    code)

  (define (current-size)
    (values (terminal-rows term) (terminal-cols term)))

  ;; Normalize state geometry if a foreground command or SIGWINCH resized tty.
  ;; Keep last-screen so render-and-present! can clear/repaint the old UI
  ;; geometry as a resize instead of repainting only non-empty new rows.
  (define (sync-size! state rows cols last-screen)
    (define-values (nr nc) (current-size))
    (cond
      [(and (= nr rows) (= nc cols))
       (values state rows cols last-screen)]
      [else
       (values (ui-resize state nr nc) nr nc last-screen)]))

  (define (finish-action state ctx tracker exit-code rows cols last-screen)
    (cond
      [exit-code
       (values state ctx tracker
               (finish! exit-code (ui-context-session ctx) state last-screen)
               last-screen)]
      [else
       (define tracker* (sync-jobs tracker (ui-context-session ctx)))
       (define-values (state* rows* cols* last*)
         (sync-size! state rows cols last-screen))
       (define screen
         (render-and-present! state* ctx rows* cols* last* #f))
       (values state* ctx tracker* #f screen)]))

  (define-values (r0 c0) (current-size))
  (define last0 (ui-render state0 ctx0))
  (present-screen! display-host #f last0 0 0)
  (define tracker0 (sync-jobs (make-job-notice-tracker) session0))

  ;; Each iteration installs its own handler so an exception always has the
  ;; current ctx available for cleanup without a mutable "active session" box.
  (define (loop state ctx rows cols tracker mask-warned? need-reap? last-screen)
    (with-handlers
        ([(λ (e) (shell-signaled? e))
          (λ (e)
            (finish! (+ 128 (shell-signaled-signal e))
                     (ui-context-session ctx) state last-screen))]
         [(λ (_) #t)
          (λ (e)
            ;; Unexpected host-loop exception: still clear transient windows,
            ;; stop docs helper, refresh jobs and HUP live jobs before boot
            ;; restores the terminal.
            (with-handlers ([exn? void])
              (finish! 1 (ui-context-session ctx) state last-screen))
            (raise e))])
      (loop-step state ctx rows cols tracker mask-warned? need-reap? last-screen)))

  (define (loop-step state ctx rows cols tracker mask-warned? need-reap? last-screen)
    (input-pump-arm! pump)
    ;; Normal event path is signalfd/input/docs only.  A 5-minute watchdog is
    ;; a last-resort health check, not a periodic poll loop.  It rescans job
    ;; pids through the job reaper (the single status owner); never use a
    ;; generic poll-all here because reaping a child behind its owner would
    ;; turn that owner's waitpid into ECHILD and strand the job entry.
    (define tick-wake
      (handle-evt
       (alarm-evt (+ (current-milliseconds) shell-watchdog-interval-ms))
       (λ (_) 'tick)))
    (define pending-completion (ui-completion-auto-pending state))
    (define completion-timer-wake
      (if pending-completion
          (handle-evt
           (alarm-evt (+ (current-milliseconds)
                         (completion-pending-delay-ms pending-completion)))
           (λ (_) 'completion-timer))
          never-evt))
    (define ready (sync input-wake sig-wake docs-wake tick-wake
                        completion-timer-wake))
    (cond
      [(eq? ready 'completion-timer)
       (define pending (ui-completion-auto-pending state))
       (cond
         [(not pending)
          (loop state ctx rows cols tracker mask-warned? need-reap? last-screen)]
         [else
          (define-values (state1 ctx1 exit1)
            (ui-completion-timer state ctx (completion-pending-token pending)))
          (define-values (state2 ctx2 tracker2 exit2 last2)
            (finish-action state1 ctx1 tracker exit1 rows cols last-screen))
          (if exit2
              exit2
              (loop state2 ctx2 rows cols tracker2 mask-warned? #t last2))])]
      [(eq? ready 'tick)
       ;; 5-minute watchdog: recover job state by per-job waitpid rescan if a
       ;; SIGCHLD invariant was somehow broken, and warn once if any
       ;; main-process thread unblocked shell signals.
       (define-values (tracker1 lines)
         (poll-notice-lines tracker (ui-context-session ctx)))
       (define violations (shell-signal-mask-violations))
       (define warn?
         (and (pair? violations) (not mask-warned?)))
       (define lines*
         (if warn?
             (append lines
                     (list (format "warning: shell signal mask invariant broken (threads: ~a)"
                                   (string-join violations " "))))
             lines))
       (define mask-warned?* (or mask-warned? warn?))
       (cond
         [(null? lines*)
          (loop state ctx rows cols tracker1 mask-warned?* #f last-screen)]
         [else
          (define state* (ui-notice state lines* ctx))
          (define screen
            (render-and-present! state* ctx rows cols last-screen #f))
          (loop state* ctx rows cols tracker1 mask-warned?* #f screen)])]
      [(eq? ready 'docs)
       (define results ((ui-capabilities-docs-drain
                         (ui-context-capabilities ctx))))
       (define state*
         (for/fold ([s state]) ([res (in-list results)])
           (ui-docs-receive s res)))
       (define screen
         (render-and-present! state* ctx rows cols last-screen #f))
       (loop state* ctx rows cols tracker mask-warned? #f screen)]
      [(eq? ready 'signal)
       (define-values (shutdown chld?) (drain-shell-signals!))
       (cond
         [shutdown
          (finish! shutdown (ui-context-session ctx) state last-screen)]
         [else
          (define reap? (or need-reap? chld?))
          (define-values (tracker1 lines)
            (if reap?
                (poll-notice-lines tracker (ui-context-session ctx))
                (values tracker '())))
          (define state* (if (null? lines) state (ui-notice state lines ctx)))
          (define screen
            (render-and-present! state* ctx rows cols last-screen #f))
          (loop state* ctx rows cols tracker1 mask-warned? #f screen)])]
      [else
       (define ev (input-pump-take! pump))
       (cond
         [(tui:key-event? ev)
          (define-values (state1 ctx1 exit1)
            (ui-handle-key state ctx
                           (tui:key-event-key ev)
                           (tui:key-event-mods ev)))
          (define-values (state2 ctx2 tracker2 exit2 last2)
            (finish-action state1 ctx1 tracker exit1 rows cols last-screen))
          (if exit2
              exit2
              (loop state2 ctx2 rows cols tracker2 mask-warned? #t last2))]
         [(tui:paste-event? ev)
          (define-values (state1 ctx1 exit1)
            (ui-handle-paste state ctx (tui:paste-event-text ev)))
          (define-values (state2 ctx2 tracker2 exit2 last2)
            (finish-action state1 ctx1 tracker exit1 rows cols last-screen))
          (if exit2
              exit2
              (loop state2 ctx2 rows cols tracker2 mask-warned? #t last2))]
         [(tui:resize-event? ev)
          (with-handlers ([exn? void]) (terminal-update-size! term))
          (define rows* (tui:resize-event-rows ev))
          (define cols* (tui:resize-event-cols ev))
          (define state* (ui-resize state rows* cols*))
          (define screen
            (render-and-present! state* ctx rows* cols* last-screen #f))
          (loop state* ctx rows* cols* tracker mask-warned? #t screen)]
         [else
          (loop state ctx rows cols tracker mask-warned? need-reap? last-screen)])]))

  (loop state0 ctx0 r0 c0 tracker0 #f #t last0))
