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
;;; Exported custom command values are visible in the s-exp environment and
;;; collected into the session command registry; run them explicitly with
;;; sh-run, e.g. (sh-run (mycmd)).

(require "../magicsh/shell/command.rkt"
         "../magicsh/shell/builtins/registry.rkt")

(provide
 (all-from-out "../magicsh/shell/builtins/registry.rkt")
 user-builtin-command-list
 user-builtin-commands)

(define user-builtin-command-list builtin-command-list)

;; Default: the full registry unchanged.  Use `commands+` to add/override
;; entries; app/runner.rkt overlays this table onto the live session command
;; registry for both shell syntax and the s-exp evaluator.
(define user-builtin-commands builtin-commands)
