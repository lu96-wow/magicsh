#lang racket

;;; rebuild/magicsh/app/boot.rkt
;;;
;;; Top-level TUI bootstrap: install signalfd policy before racket-tui's
;;; resize monitor, open/close the explicit main-screen terminal, run the
;;; REPL loop and restore terminal state exactly once.

(require "../tty/terminal.rkt"
         "../os/linux/signal.rkt"
         "../exec/signals.rkt"
         "repl-runner.rkt")

(provide run!)

(define (run!)
  (define final-code 0)
  (define term #f)
  (define cleaned? #f)

  (define (cleanup! code)
    (unless cleaned?
      (set! cleaned? #t)
      (when term
        (with-handlers ([exn? void]) (terminal-close! term))))
    code)

  ;; Install the shell signal policy BEFORE tui starts its resize monitor
  ;; (tui saves/restores the surrounding signal mask around signalfd).
  (void (install-signal-policy!))

  (set! term (terminal-open!))
  (with-handlers
      ([(λ (e) (shell-signaled? e))
        (λ (e) (set! final-code (+ 128 (shell-signaled-signal e))))]
       [(λ (_) #t)
        (λ (e)
          (cleanup! 1)
          (raise e))])
    (set! final-code (run-repl term)))
  (void (cleanup! final-code))
  (exit final-code))
