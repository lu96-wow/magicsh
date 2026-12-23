#lang racket

;;; rebuild/magicsh/app/boot.rkt
;;;
;;; Top-level TUI bootstrap: install signalfd policy before racket-tui's
;;; resize monitor, open/close the explicit main-screen terminal, run the
;;; REPL loop and restore terminal state exactly once.

(require "../tty/terminal.rkt"
         "../os/linux/signal.rkt"
         "../os/signals.rkt"
         "repl-runner.rkt")

(provide run!)

(define (run!)
  (void (install-signal-policy!))
  (define term (terminal-open!))
  (define final-code
    (dynamic-wind
      void
      (λ ()
        (with-handlers
            ([(λ (e) (shell-signaled? e))
              (λ (e) (+ 128 (shell-signaled-signal e)))])
          (run-repl term)))
      (λ ()
        (with-handlers ([exn? void])
          (terminal-close! term)))))
  (exit final-code))
