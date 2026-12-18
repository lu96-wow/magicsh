#lang racket

;;; rebuild/magicsh/app/runner.rkt
;;;
;;; Assemble terminal lease, default session/profile and the rich buoy surface,
;;; then run the D2 TUI host loop.

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../env/default.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "../exec/host.rkt"
         "../exec/io.rkt"
         "../ui/display-profile.rkt"
         "../ui/buoy-surface.rkt"
         "../session.rkt"
         "tui-loop.rkt")

(provide run-repl)

(define (run-repl term)
  (define lease (make-terminal-lease term))
  (define profile default-display-profile)
  (define session0
    (make-session
     #:config-env default-config-env
     #:runtime-env (initial-runtime-env)
     #:racket-context (make-racket-context)
     #:display-profile profile
     #:host default-host
     #:io (io-ports (current-input-port)
                    (current-output-port)
                    (current-error-port))))
  (define state0
    (make-buoy-surface-state #:profile profile
                             #:rows (terminal-rows term)
                             #:cols (terminal-cols term)))
  (define surface (make-buoy-surface #:state state0 #:profile profile))
  (run-ui-session term lease session0 surface state0))
