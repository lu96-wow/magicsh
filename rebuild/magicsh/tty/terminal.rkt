#lang racket

;;; rebuild/magicsh/tty/terminal.rkt - explicit terminal lifecycle (main screen only)
;;;
;;; Responsibility:
;;;   * open/close a terminal session explicitly (no with-tui wrapper): save
;;;     cooked termios, enter raw mode, probe capabilities through tui, choose
;;;     features/colors, configure newline handling + buffered output
;;;   * restore all terminal state on close (paste, scroll region, cursor/style,
;;;     termios, resize monitor, tui globals)
;;;   * keep the REPL on the main screen: never enable the alternate screen or
;;;     mouse tracking, preserving terminal-native wheel scrollback/selection
;;;   * track current rows/cols and pause/resume interactive features around a
;;;     foreground program handoff (bracketed paste is the only such feature)
;;;
;;; Raw/normalized input events and immediate output/DSR primitives come from
;;; racket-tui; shell/process handoff lives in tty/lease.rkt.

(require
 (only-in tui
          terminal? probe-caps features-of features-paste?
          current-features use-color-from-features!
          init-newline-var reset-newline-var
          enable-bracketed-paste! disable-bracketed-paste!
          set-buffered-mode! set-immediate-mode! flush!
          get-window-size resize-monitor-stop
          cursor-show style-reset put-reset
          put-cursor-save put-cursor-restore scroll-region-reset)
 "../os/linux/termios.rkt")

(provide
 terminal-state? terminal-open! terminal-close!
 terminal-rows terminal-cols terminal-features
 terminal-update-size!
 terminal-cooked-state terminal-raw-state
 terminal-paste-supported? terminal-pause-features! terminal-resume-features!)

(struct terminal-state
  (rows cols features paste-supported? paste-active? cooked-state raw-state old-features open?)
  #:mutable)

(define (terminal-rows t) (terminal-state-rows t))
(define (terminal-cols t) (terminal-state-cols t))
(define (terminal-features t) (terminal-state-features t))
(define (terminal-cooked-state t) (terminal-state-cooked-state t))
(define (terminal-raw-state t) (terminal-state-raw-state t))
(define (terminal-paste-supported? t) (terminal-state-paste-supported? t))

(define (terminal-update-size! t)
  (define-values (r c) (get-window-size))
  (when (and (exact-positive-integer? r) (exact-positive-integer? c))
    (set-terminal-state-rows! t r)
    (set-terminal-state-cols! t c)
    #t))

(define (terminal-open!)
  (unless (terminal?) (error 'terminal-open! "not a terminal"))
  (define cooked (read-termios-state))
  (define raw (make-raw-state cooked))
  (define old-features (current-features))
  (define t #f)
  (with-handlers
      ([exn?
        (λ (e)
          (when t
            (with-handlers ([exn? void])
              (when (terminal-state-paste-active? t)
                (disable-bracketed-paste!))
              (flush!)
              (apply-termios-state! cooked)
              (resize-monitor-stop)
              (reset-newline-var)
              (current-features old-features)
              (set-immediate-mode!)))
          (with-handlers ([exn? void])
            (apply-termios-state! cooked))
          (raise e))])
    (apply-termios-state! raw)
    (init-newline-var)
    (define caps (probe-caps))
    (define f (features-of caps))
    (current-features f)
    (use-color-from-features! f)
    (define paste? (and (features-paste? f) #t))
    (when paste? (enable-bracketed-paste!))
    (define-values (r c) (get-window-size))
    (define rows (if (and (exact-positive-integer? r)) r 24))
    (define cols (if (and (exact-positive-integer? c)) c 80))
    (set! t
          (terminal-state rows cols f paste? paste?
                           cooked raw old-features #t))
    (set-buffered-mode!)
    t))

(define (terminal-close! t)
  (when (and t (terminal-state-open? t))
    (set-terminal-state-open?! t #f)
    (define (step label thunk)
      (with-handlers ([exn? (λ (e) (eprintf "magicsh: terminal-close ~a: ~a\n" label (exn-message e)))])
        (thunk)))
    (step "paste-disable"
          (λ ()
            (when (terminal-state-paste-active? t)
              (disable-bracketed-paste!)
              (set-terminal-state-paste-active?! t #f))))
    (step "flush" flush!)
    (step "scroll-region"
          (λ ()
            (put-cursor-save)
            (scroll-region-reset)
            (put-cursor-restore)))
    (step "cursor-show" cursor-show)
    (step "style-reset" style-reset)
    (step "flush2" flush!)
    (step "termios-restore"
          (λ () (apply-termios-state! (terminal-state-cooked-state t))))
    (step "resize-monitor-stop" resize-monitor-stop)
    (step "newline-var" reset-newline-var)
    (step "features-restore"
          (λ () (current-features (terminal-state-old-features t))))
    (step "immediate-mode" set-immediate-mode!)
    (step "flush3" flush!))
  (void))

;; ── interactive feature suspension for foreground handoff ────────────

(define (terminal-pause-features! t)
  (when (terminal-state-paste-active? t)
    (disable-bracketed-paste!)
    (set-terminal-state-paste-active?! t #f)
    (flush!))
  (void))

(define (terminal-resume-features! t)
  (when (and (terminal-state-paste-supported? t)
             (not (terminal-state-paste-active? t)))
    (enable-bracketed-paste!)
    (set-terminal-state-paste-active?! t #t)
    (flush!))
  (void))
