#lang racket

;;; magicsh - interactive shell REPL on the physical main screen
;;;
;;; Thin entry point: the refactored implementation lives under magicsh/:
;;;   * app/boot.rkt      signal policy + terminal lifecycle + cleanup
;;;   * app/runner.rkt    effect interpreter + event loop
;;;   * tty/*             termios lease / DSR handoff
;;;   * editor/ui/render  pure input-time model and serialization
;;;   * shell/*           parser/command/executor/jobs/sexp
;;;   * os/linux/*        FFI boundary (termios/fd/process/signal)

(require "magicsh/app/boot.rkt")

(run!)
