#lang racket

;;; magicsh/session.rkt
;;;
;;; Top-level session assembly:
;;;   session = config-env + runtime-env + racket-context + host + io
;;;
;;; config-env is snapshot-able configuration; runtime-env /
;;; racket-context / host are session runtime state.  Display profile is
;;; UI configuration and lives in ui-context, not in session.

(require "env/config.rkt"
         "env/default.rkt"
         "env/runtime.rkt"
         "env/diff.rkt"
         "racket/context.rkt"
         "exec/host.rkt"
         "exec/io.rkt"
         "exec/runner.rkt"
         "os/process-ops.rkt"
         "jobs/table.rkt"
         "jobs/operations.rkt"
         "repl/evaluator.rkt")

(provide
 (struct-out session)
 make-session
 session-run-source
 session-run-trap-action
 session-run-command
 session-eval-repl
 session-config-diff
 session-install-signals!
 session-hup-jobs!
 run-source)

(struct session
  (config-env runtime-env racket-context host io)
  #:transparent)

(define (make-session
         #:config-env [cfg default-config-env]
         #:runtime-env [rt (initial-runtime-env)]
         #:racket-context [rctx (make-racket-context)]
         #:host [host default-host]
         #:io [io (current-io)])
  (session cfg rt rctx host io))

(define (session-run-command sess comp
                             #:io [io (session-io sess)]
                             #:host [host (session-host sess)])
  (define-values (cfg* rt* status effects)
    (run-command (session-config-env sess)
                 (session-runtime-env sess)
                 (session-racket-context sess)
                 comp
                 #:io io
                 #:host host))
  (values (struct-copy session sess
                       [config-env cfg*]
                       [runtime-env rt*])
          status
          effects))

(define (session-run-source sess source
                            #:io [io (session-io sess)]
                            #:host [host (session-host sess)])
  (define-values (cfg* rt* status effects)
    (run-source (session-config-env sess)
                (session-runtime-env sess)
                (session-racket-context sess)
                source
                #:io io
                #:host host))
  (values (struct-copy session sess
                       [config-env cfg*]
                       [runtime-env rt*])
          status
          effects))

(define (session-run-trap-action sess source
                                  #:io [io (session-io sess)]
                                  #:host [host (session-host sess)])
  (define-values (cfg* rt* status effects)
    (run-trap-source (session-config-env sess)
                     (session-runtime-env sess)
                     (session-racket-context sess)
                     source
                     #:io io
                     #:host host))
  (values (struct-copy session sess
                       [config-env cfg*]
                       [runtime-env rt*])
          status
          effects))

(define (session-eval-repl sess source
                            #:io [io (session-io sess)]
                            #:host [host (session-host sess)])
  (define-values (cfg* rt* status eval-values effects)
    (eval-repl-source (session-config-env sess)
                      (session-runtime-env sess)
                      (session-racket-context sess)
                      source
                      #:io io
                      #:host host))
  (values (struct-copy session sess
                       [config-env cfg*]
                       [runtime-env rt*])
          status
          eval-values
          effects))

;; Config diff of the session's config-env against the default baseline.
;; UI code displays this value; it does not need to know the baseline itself.
(define (session-config-diff sess)
  (config-env-diff default-config-env (session-config-env sess)))

(define (session-install-signals! sess)
  (define ops (host-process-ops (session-host sess)))
  (when (process-ops? ops)
    ((process-ops-install-signals! ops)))
  sess)

(define (session-hup-jobs! sess)
  (define ops (host-process-ops (session-host sess)))
  (define jr (runtime-env-job-runtime (session-runtime-env sess)))
  (when (and jr (process-ops? ops))
    (runtime-hup-all-jobs! jr ops))
  (void))
