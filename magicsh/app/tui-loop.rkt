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
         "../ui/core/prompt-sync.rkt"
         "../posix/state.rkt"
         "../ui/core/stack.rkt"
         "../ui/core/window.rkt"
         "../ui/apps/docs.rkt"
         "../ui/apps/completion.rkt"
         "../ui/render/default-view.rkt"
         "../ui/render/geometry.rkt"
         "../ui/render/frame.rkt"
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

  ;; Keep the terminal scroll region bounded by the input window bottom (the
  ;; top of any bottom dock).  Then newline/command output scrolls only the
  ;; input/history area above the dock, while the dock itself stays fixed.
  (define (sync-scroll-boundary! state ctx)
    (define iv (ui-state-input state))
    (define-values (rows _cols) (input-view-terminal-size iv))
    (define bottom (rect-bottom (input-view-window-rect iv)))
    ((ui-capabilities-set-scroll-boundary!
      (ui-context-capabilities ctx))
     (and (< bottom rows) bottom)))

  (define (render-and-present! state ctx rows cols last-screen force-redraw?)
    (sync-scroll-boundary! state ctx)
    (define screen (ui-render state ctx))
    (define redraw-all? (or force-redraw? (unbox redraw?)))
    (set-box! redraw? #f)
    (cond
      ;; A size change invalidates the old screen geometry but not the fact
      ;; that old non-empty rows were drawn by us.  Resize handlers remap old
      ;; screen rows through the terminal's actual cursor shift before calling
      ;; this, so normal diffing preserves rows that were empty in both old and
      ;; new models (real terminal history/scrollback).
      [(and last-screen
            (or (not (= (screen-width last-screen) cols))
                (not (= (screen-height last-screen) rows))))
       (present-resize! display-host last-screen screen 0 0)]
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

  ;; Execute trapped signal actions sequentially through the lease-aware host
  ;; capability.  Stops at the first action that explicitly exits the shell.
  ;; Returns (values session' exit-code-or-#f notices).
  (define (run-trap-actions! ctx sess actions)
    (define caps (ui-context-capabilities ctx))
    (let loop-traps ([rest actions]
                     [sess sess]
                     [exit-code #f]
                     [notices '()])
      (cond
        [(or (null? rest) exit-code)
         (values sess exit-code notices)]
        [else
         (define-values (sess* _status exit* notices*)
           ((ui-capabilities-run-trap caps) sess (car rest)))
         (loop-traps (cdr rest)
                     sess*
                     exit*
                     (append notices notices*))])))

  (define (current-size)
    (values (terminal-rows term) (terminal-cols term)))

  ;; Normalize state geometry if a foreground command changed tty size.
  ;; The old screen was committed to terminal history before/around the
  ;; command, so drop it instead of clearing those physical rows; the fresh
  ;; render paints only new non-empty UI rows and preserves scrollback.
  (define (sync-size! state rows cols last-screen)
    (define-values (nr nc) (current-size))
    (cond
      [(and (= nr rows) (= nc cols))
       (values state rows cols last-screen)]
      [else
       (values (ui-resize state nr nc) nr nc #f)]))

  (define (query-cursor-safe ctx)
    (with-handlers ([exn? (λ (_) (values #f 0 0))])
      ((ui-capabilities-query-cursor (ui-context-capabilities ctx)))))

  (define (old-cursor-terminal-row state last-screen)
    (define c (and last-screen (screen-primary-cursor last-screen)))
    (if c
        (cursor-row c)
        (terminal-point-row
         (input-layout-cursor-terminal
          (layout-input (ui-state-input state))))))

  ;; A terminal resize reflows existing main-screen content (often keeping the
  ;; bottom anchored and pulling scrollback rows into view).  Query the real
  ;; cursor so we know the vertical shift, remap only old UI rows to their new
  ;; positions, and re-anchor the live input view to that real terminal row.
  ;; This keeps history/scrollback intact instead of clearing newly exposed rows.
  (define (resize-state state ctx old-rows old-cols new-rows new-cols last-screen)
    (define old-anchor (input-view-anchor-row (ui-state-input state)))
    (define old-cursor-row (old-cursor-terminal-row state last-screen))
    (define-values (ok? cr _cc) (query-cursor-safe ctx))
    (define delta
      (if ok?
          (- cr old-cursor-row)
          (- new-rows old-rows)))
    (define state1 (ui-resize state new-rows new-cols))
    (define iv1 (ui-state-input state1))
    (define anchor-row*
      (cond
        [(and ok? (eq? (ui-state-focus-id state1) 'input))
         (define il (layout-input iv1))
         (define local-row
           (- (visual-point-row (input-layout-cursor-visual il))
              (input-layout-drop il)))
         (- cr local-row)]
        [else (+ old-anchor delta)]))
    (define state2
      (ui-state-set-input
       state1
       (input-view-set-anchor iv1 anchor-row* (input-view-anchor-col iv1))))
    ;; If a bottom dock (or the top boundary) forces the live cursor above the
    ;; terminal's real cursor row, scroll the terminal up by that difference so
    ;; the vacated rows enter scrollback instead of being overwritten.
    (define il2 (layout-input (ui-state-input state2)))
    (define placed-cursor-row
      (terminal-point-row (input-layout-cursor-terminal il2)))
    (define scroll-up-k
      (if (and ok?
               (eq? (ui-state-focus-id state2) 'input)
               (< placed-cursor-row cr))
          (- cr placed-cursor-row)
          0))
    (define state3
      (if (> scroll-up-k 0)
          (begin
            ;; Resize scrolls the whole physical screen; re-bound the region to
            ;; the new dock only when rendering the resized state.
            ((ui-capabilities-set-scroll-boundary!
              (ui-context-capabilities ctx)) #f)
            ((ui-capabilities-scroll-up! (ui-context-capabilities ctx))
             scroll-up-k)
            ;; Anchor at the row where the live view now physically sits.
            (let ([iv2 (ui-state-input state2)])
              (ui-state-set-input
               state2
               (input-view-set-anchor iv2 (input-layout-top-row il2)
                                      (input-view-anchor-col iv2)))))
          state2))
    (define remapped-old
      (and last-screen
           (screen-remap-resize last-screen new-cols new-rows delta)))
    (values state3 remapped-old))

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
  (sync-scroll-boundary! state0 ctx0)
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
       (define sess0 (ui-context-session ctx))
       (define trap-table
         (runtime-env-traps (session-runtime-env sess0)))
       (define-values (shutdown chld? trap-actions)
         (drain-shell-signals! #:trap-table trap-table))
       (cond
         [shutdown
          (finish! shutdown sess0 state last-screen)]
         [else
          ;; Trapped actions update config/runtime state synchronously.
          (define-values (sess1 trap-exit trap-notices)
            (run-trap-actions! ctx sess0 trap-actions))
          (cond
            [trap-exit
             (finish! trap-exit sess1 state last-screen)]
            [else
             (define ctx* (ui-context-with-session ctx sess1))
             (define state0*
               (if (null? trap-actions)
                   state
                   (ui-sync-input-prompt state ctx*)))
             (define reap? (or need-reap? chld?))
             (define-values (tracker1 lines)
               (if reap?
                   (poll-notice-lines tracker sess1)
                   (values tracker '())))
             (define all-lines (append trap-notices lines))
             (define state* (if (null? all-lines)
                                state0*
                                (ui-notice state0* all-lines ctx*)))
             (define screen
               (render-and-present! state* ctx* rows cols last-screen #f))
             (loop state* ctx* rows cols tracker1 mask-warned? #f screen)])])]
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
          (define-values (state* remapped-old)
            (resize-state state ctx rows cols rows* cols* last-screen))
          (define screen
            (render-and-present! state* ctx rows* cols* remapped-old #f))
          (loop state* ctx rows* cols* tracker mask-warned? #t screen)]
         [else
          (loop state ctx rows cols tracker mask-warned? need-reap? last-screen)])]))

  (loop state0 ctx0 r0 c0 tracker0 #f #t last0))
