#lang racket

;;; rebuild/magicsh/app/repl-runner.rkt
;;;
;;; Assemble terminal lease, default session, and the composed default UI.
;;; The runner is just composition: it chooses a handler/renderer bundle and
;;; passes those functions to the generic TUI host loop.

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../os/linux/fd.rkt"
         "../env/default.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "../exec/host.rkt"
         "../exec/io.rkt"
         "../ui/display-profile.rkt"
         "../ui/controller.rkt"
         "../session.rkt"
         "tui-loop.rkt")

(provide run-repl)

(define (run-repl term)
  (define lease (make-terminal-lease term))
  (define profile default-display-profile)
  ;; Main-screen mode starts wherever the shell cursor currently is, not at
  ;; the top-left cell.  Query the real cursor before building the initial view.
  (define-values (cursor-ok? cursor-row cursor-col)
    (with-handlers ([exn? (λ (e) (values #f 0 0))])
      (lease-query-cursor! lease)))
  (define terminal-io?
    (and (tty-fd? 0) (tty-fd? 1) (tty-fd? 2)))
  (define session0
    (make-session
     #:config-env default-config-env
     #:runtime-env (initial-runtime-env)
     #:racket-context (make-racket-context)
     #:display-profile profile
     #:host default-host
     #:io (io-ports (current-input-port)
                    (current-output-port)
                    (current-error-port)
                    terminal-io?)))
  (define state0
    (make-default-ui-state
     profile
     #:rows (terminal-rows term)
     #:cols (terminal-cols term)
     #:cwd (runtime-env-cwd (session-runtime-env session0))
     #:anchor-row (if cursor-ok? cursor-row 0)
     #:anchor-col (if cursor-ok? cursor-col 0)))
  (run-tui-loop term lease session0 profile state0))
