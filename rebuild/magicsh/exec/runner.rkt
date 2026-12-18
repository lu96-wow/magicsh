#lang racket

;;; rebuild/magicsh/exec/runner.rkt
;;;
;;; Explicit execution boundary:
;;;
;;;   (run-source config-env runtime-env racket-context source
;;;               #:io io #:host host)
;;;     -> (values config-env' runtime-env' status effects)
;;;
;;; Observation commands return the same config-env value; `cd` replaces only
;;; runtime-env; `export`/`unset` replace only config-env; `sh-def` bodies run
;;; inside the supplied racket-context.

(require racket/list
         "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "context.rkt"
         "computation.rkt"
         "control.rkt"
         "signals.rkt"
         "compile.rkt"
         "transform.rkt"
         "host.rkt"
         "io.rkt")

(provide
 run-source
 run-command
 invoke-argv
 current-io)

(define (current-io)
  (io-ports (current-input-port)
            (current-output-port)
            (current-error-port)))

;; Invoke an argv against the current config-env's shell-bindings.
;; Missing bindings never fall through to an external program: they report a
;; clear error and status 127.
(define (invoke-argv ctx argv)
  (unless (and (pair? argv) (andmap string? argv))
    (error 'invoke-argv "argv must be a non-empty list of strings, got: ~s" argv))
  (define cfg (sh-ctx-config ctx))
  (define name (car argv))
  (define entry (config-env-binding-entry cfg name))
  (cond
    ;; Explicit unbind tombstone never falls through to an external program.
    [(config-tombstone? entry)
     (io-write-err (sh-ctx-io ctx)
                   (format "magicsh: ~a: command not found\n" name))
     (values (sh-ctx-add-effect ctx 'command/missing name) 127)]
    [else
     (define binding
       (if entry (config-env-binding cfg name) #f))
     (define spec
       (cond
         [binding
          ;; A binding that points at a removed definition is an error; it
          ;; must not silently resolve to an external program.
          (config-env-resolve-ref cfg binding)]
         [else
          ;; Unknown shell name: ordinary shell PATH external fallback.
          (make-external-spec name name)]))
     (cond
       [(not spec)
        (io-write-err (sh-ctx-io ctx)
                      (format "magicsh: ~a: shell binding points to a missing definition\n"
                              name))
        (values (sh-ctx-add-effect ctx 'command/missing-def
                                   (list name (command-ref-target binding)))
                127)]
       [else
        (define rctx (sh-ctx-racket-context ctx))
        (define ctx1
          (sh-ctx-add-effect ctx 'command/invoke
                             (list name (command-spec-kind spec))))
        ;; command handlers receive arguments excluding the command name
        (cond
          [(eq? (command-spec-kind spec) 'shell-function)
           (define handler
             (shell-function-handler spec rctx))
           (handler (cdr argv) ctx1)]
          [else
           (define handler (compile-command-spec spec rctx))
           (handler (cdr argv) ctx1)])])]))

(define (shell-function-handler spec rctx)
  (define cache-key
    (list 'shell-function-handler spec (racket-context-generation rctx)))
  (or (racket-context-cache-ref rctx cache-key #f)
      (let ([handler (shell-function-spec->handler spec)])
        (racket-context-cache-set! rctx cache-key handler)
        handler)))

(define (eval-source-in-ctx ctx source)
  (run-comp (source->computation source) ctx))

;; Execute an explicit computation/command-spec source value.
(define (run-command cfg rt rctx comp
                     #:io [io (current-io)]
                     #:host [host default-host])
  (unless (config-env? cfg)
    (error 'run-command "expected config-env, got: ~s" cfg))
  (unless (runtime-env? rt)
    (error 'run-command "expected runtime-env, got: ~s" rt))
  (unless (racket-context? rctx)
    (error 'run-command "expected racket-context, got: ~s" rctx))
  (define ctx0
    (make-sh-ctx cfg rt rctx io host
                 #:invoker invoke-argv
                 #:source-runner eval-source-in-ctx))
  (with-handlers
      ([shell-exit?
        (λ (e)
          (define c (shell-exit-ctx e))
          (values (sh-ctx-config c)
                  (sh-ctx-runtime c)
                  (shell-exit-code e)
                  (sh-ctx-effects c)))]
       [shell-interrupted?
        (λ (e)
          (values cfg rt (+ 128 (shell-interrupted-signal e)) '()))])
    (define-values (ctx* status)
      (run-comp (normalize-comp comp) ctx0))
    (values (sh-ctx-config ctx*)
            (sh-ctx-runtime ctx*)
            status
            (sh-ctx-effects ctx*))))

;; Public boundary used by shell/s-exp modes.
(define (run-source cfg rt rctx source
                    #:io [io (current-io)]
                    #:host [host default-host])
  (define comp
    (cond
      [(string? source) (source->computation source)]
      [else (normalize-comp source)]))
  (run-command cfg rt rctx comp #:io io #:host host))
