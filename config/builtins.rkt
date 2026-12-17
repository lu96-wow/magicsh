#lang racket

;;; magicsh - built-in command configuration
;;;
;;; The implementation lives in magicsh/shell/builtins/{core,job-control}.rkt;
;;; registry.rkt exposes every builtin as a callable command value.  Compose
;;; or override commands here:
;;;
;;;   (define mycmd
;;;     (command-lambda "mycmd"
;;;                     (λ (args in out) (out "hi\n") 0)))
;;;   (define user-builtin-commands
;;;     (commands+ builtin-commands
;;;                (make-command-table (list mycmd))))
;;;
;;; Exported custom command values are visible in the s-exp environment as lazy
;;; command specs; run them explicitly, e.g. (sh-run (mycmd)), because this
;;; module is loaded as a configured s-expression dependency by app/runner.rkt.

(require "../magicsh/shell/command.rkt"
         "../magicsh/shell/builtins/registry.rkt")

(provide
 (all-from-out "../magicsh/shell/builtins/registry.rkt")
 user-builtin-command-list
 user-builtin-commands)

(define user-builtin-command-list builtin-command-list)

;; Default: the full registry unchanged.  Use `commands+` to add/override
;; entries; the resulting table is applied after the s-exp command table so
;; configured builtins win in shell-syntax resolution.
(define user-builtin-commands builtin-commands)
