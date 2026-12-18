#lang racket

;;; magicsh - session shell command environment

(require "command.rkt"
         "builtins/registry.rkt")

(provide
 current-shell-commands
 current-command-registry
 register-command! set-command! unregister-command!
 lookup-command)

;; Session command environment.  Prefer a mutable command-registry; a plain
;; command-table is also accepted for read-only/test parameterizations.
(define current-shell-commands
  (make-parameter (make-command-registry builtin-commands)))

(define current-command-registry current-shell-commands)

(define (require-live-registry who env)
  (cond
    [(command-registry? env) env]
    [else (error who "current command environment is not a mutable command registry")]))

(define (resolve-registry who registry)
  (require-live-registry who (or registry (current-shell-commands))))

(define (register-command! cmd [registry #f])
  (command-registry-set! (resolve-registry 'register-command! registry) cmd)
  (void))

(define set-command! register-command!)

(define (unregister-command! name [registry #f])
  (command-registry-remove! (resolve-registry 'unregister-command! registry)
                            name))

(define (lookup-command name [env #f])
  (command-env-ref (or env (current-shell-commands)) name))
