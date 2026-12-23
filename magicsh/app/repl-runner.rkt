#lang racket

;;; magicsh/app/repl-runner.rkt
;;;
;;; Assemble terminal lease, default session, and the composed default UI.
;;; The runner is just composition: it chooses a handler/renderer bundle and
;;; passes those functions to the generic TUI host loop.

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../os/linux/fd.rkt"
         "../env/default.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../exec/host.rkt"
         "../exec/io.rkt"
         "../ui/profile/display-profile.rkt"
         "../ui/core/controller.rkt"
         "../session.rkt"
         "startup-config.rkt"
         "tui-loop.rkt")

(provide run-repl)

(define (run-repl term #:read-event [read-event #f])
  (define lease (make-terminal-lease term))
  (define profile default-display-profile)
  (define terminal-io?
    (and (tty-fd? 0) (tty-fd? 1) (tty-fd? 2)))
  (define session0
    (make-session
     #:config-env default-config-env
     #:runtime-env (initial-runtime-env #:interactive? #t)
     #:racket-context (make-racket-context)
     #:host default-host
     #:io (io-ports (current-input-port)
                    (current-output-port)
                    (current-error-port)
                    terminal-io?)))
  ;; Startup boot scripts run in cooked mode before the live UI is mounted:
  ;; ~/.config/magic/boot (shell) then ~/.config/magic/boot-r
  ;; (repl, full evaluator including env load/use APIs).  config is reserved
  ;; for the future configuration file and is not loaded yet.
  (define-values (session1 _startup-result)
    (lease-run! lease
                (λ ()
                  (load-startup-config session0
                                       #:config-dir (default-config-dir)))))
  ;; Main-screen mode starts wherever the shell cursor currently is, not at
  ;; the top-left cell.  Query the real cursor after startup script output has
  ;; finished and before building the initial view.
  (define-values (cursor-ok? cursor-row cursor-col)
    (with-handlers ([exn? (λ (e) (values #f 0 0))])
      (lease-query-cursor! lease)))
  (define state0
    (make-default-ui-state
     profile
     #:session session1
     #:rows (terminal-rows term)
     #:cols (terminal-cols term)
     #:cwd (runtime-env-cwd (session-runtime-env session1))
     #:anchor-row (if cursor-ok? cursor-row 0)
     #:anchor-col (if cursor-ok? cursor-col 0)))
  (if read-event
      (run-tui-loop term lease session1 profile state0
                    #:read-event read-event)
      (run-tui-loop term lease session1 profile state0)))
