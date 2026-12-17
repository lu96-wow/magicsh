#lang racket

;;; magicsh - session-level shell command environment parameter

(require "builtins/registry.rkt")

(provide current-shell-commands)

;; Command environment used by shell-execute-* and default s-exp execution.
;; The REPL parameterizes this to the command table collected from the
;; configured s-expression environment dependencies.
(define current-shell-commands (make-parameter builtin-commands))
