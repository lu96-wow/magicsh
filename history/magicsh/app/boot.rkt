#lang racket

;;; magicsh - top-level bootstrap and deterministic cleanup
;;;
;;; Responsibility:
;;;   * install the shell signal policy BEFORE racket-tui starts its resize
;;;     monitor / signalfd (tui saves/restores the surrounding signal mask)
;;;   * open/close the explicit main-screen terminal session
;;;   * run the REPL runner and map shell-signaled to an exit code
;;;   * on exit HUP unfinished jobs and restore terminal state exactly once

(require "../tty/terminal.rkt"
         "../shell/jobs/table.rkt"
         "../shell/jobs/operations.rkt"
         "../shell/signals.rkt"
         "../os/linux/signal.rkt"
         "runner.rkt")

(provide run!)

(define (run!)
  (define final-code 0)
  (define term #f)
  (define cleaned? #f)

  (define (cleanup! code)
    (unless cleaned?
      (set! cleaned? #t)
      (when (current-exit-job-hup?)
        (with-handlers ([exn? void])
          (runtime-hup-all-jobs! (current-shell-runtime))))
      (when term
        (with-handlers ([exn? void]) (terminal-close! term))))
    code)

  ;; Install the shell signal policy before tui's resize monitor starts (its
  ;; SIGWINCH signalfd saves/restores the surrounding thread mask).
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
