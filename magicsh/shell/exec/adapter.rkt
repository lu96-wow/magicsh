#lang racket

;;; magicsh - REPL-facing shell execution adapters

(require racket/port
         "../io.rkt"
         "../env.rkt"
         "../state.rkt"
         "../control.rkt"
         "../registry.rkt"
         "../signals.rkt"
         "../syntax/ast.rkt"
         "../../os/linux/signal.rkt"
         "program.rkt")

(provide default-shell-io shell-execute-program! shell-execute-source!)

;; ── convenience runtime adapters ──────────────────────────────────────

(define (default-shell-io)
  (io-ports (current-input-port)
            (current-output-port)
            (current-error-port)
            #f))

(define (shell-execute-program! program [status (current-shell-status)])
  (install-signal-policy!)
  (define st0 (shell-state-with-status (initial-shell-state) status))
  (define-values (st result)
    (shell-run-program st0 program (default-shell-io) (current-shell-commands)))
  (sync-shell-state! st)
  (current-shell-status result)
  result)

(define (shell-execute-source! source [status (current-shell-status)])
  (with-handlers
      ([(λ (e)
          (and (exn:fail? e)
               (not (shell-incomplete? e))
               (not (shell-exit? e))
               (not (shell-interrupted? e))
               (not (shell-signaled? e))))
        (λ (e)
          (eprintf "magicsh: ~a\n" (exn-message e))
          (flush-output (current-error-port))
          (current-shell-status 1)
          1)])
    (install-signal-policy!)
    (define st0 (shell-state-with-status (initial-shell-state) status))
    (define-values (st result)
      (shell-run-source st0 source (default-shell-io) (current-shell-commands)))
    (sync-shell-state! st)
    (current-shell-status result)
    result))
