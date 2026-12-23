#lang racket

;;; magicsh/app/boot.rkt
;;;
;;; Top-level TUI bootstrap: install signalfd policy before racket-tui's
;;; resize monitor, open/close the explicit main-screen terminal, run the
;;; REPL loop and restore terminal state exactly once.

(require "../tty/terminal.rkt"
         "../os/linux/signal.rkt"
         "../os/signals.rkt"
         "startup-check.rkt"
         "repl-runner.rkt")

(provide run!)

(define (ensure-supported-os!)
  (define c (check-os))
  (when (startup-check-error? c)
    (displayln (format-startup-check-line c) (current-error-port))
    (flush-output (current-error-port))
    (exit 1)))

(define (run! #:read-event [read-event #f])
  (ensure-supported-os!)
  (void (install-signal-policy!))
  (define term (terminal-open!))
  (define final-code
    (dynamic-wind
      void
      (λ ()
        (with-handlers
            ([(λ (e) (shell-signaled? e))
              (λ (e) (+ 128 (shell-signaled-signal e)))])
          (run-repl term #:read-event read-event)))
      (λ ()
        (with-handlers ([exn? void])
          (terminal-close! term)))))
  (exit final-code))
