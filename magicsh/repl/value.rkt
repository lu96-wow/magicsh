#lang racket

;;; magicsh/repl/value.rkt - repl command definition handle
;;;
;;; Value returned by `define-sh` and bound to the repl definition name.
;;; It carries the definition key, the current serializable command-spec and
;;; the compiled repl callable.  Calling it with command arguments returns the
;;; lazy sh-comp, e.g. (sh-run (greet "world")); passing it to
;;; `bind-shell-command` binds the shell name to the underlying definition.
;;; This value is repl runtime state, not config-env/snapshot data.

(require "../exec/computation.rkt")

(provide
 (struct-out sh-def-value)
 sh-def-value?
 sh-def-value-name
 sh-def-value-spec
 sh-def-value-proc)

(define (check-sh-def-result name value)
  (unless (or (sh-comp? value) (procedure? value))
    (error 'sh-def-value
           "command ~a: define-sh body must return a shell computation (sh-comp), got: ~s\n  Use (sh-cmd ...) or (sh-parse ...). For a plain Racket body that returns a string/status, use define-sh-lambda."
           name value))
  value)

(struct sh-def-value
  (name    ; symbol definition key in config-env.command-defs
   spec    ; command-spec (kind 'sh-def)
   proc)   ; compiled repl callable: args -> sh-comp
  #:transparent
  #:property prop:procedure
  (λ (self . args)
    (check-sh-def-result
     (sh-def-value-name self)
     (apply (sh-def-value-proc self) args))))
