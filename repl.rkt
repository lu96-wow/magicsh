#lang racket

;;; repl.rkt - interactive TUI entry point for the rebuilt shell
;;;
;;; Runs lightweight startup checks before loading the Linux terminal/TUI
;;; modules so unsupported OS / non-TTY / startup script problems are reported clearly.

(require racket/runtime-path
         "magicsh/app/startup-check.rkt")

;; Resolve boot.rkt relative to this source file, not to current-directory.
;; A plain string in dynamic-require is interpreted relative to the cwd, so
;; launching repl.rkt from outside the project directory used to look for
;; <cwd>/magicsh/app/boot.rkt and fail.
(define-runtime-path boot-path "magicsh/app/boot.rkt")

(define checks (run-startup-checks))
(define fatal? (report-startup-checks! checks (current-error-port)))
(cond
  [fatal? (exit 1)]
  [else
   (define run! (dynamic-require boot-path 'run!))
   (run!)])
