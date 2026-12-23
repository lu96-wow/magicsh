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
         "../racket/context.rkt"
         "context.rkt"
         "computation.rkt"
         "control.rkt"
         "../os/signals.rkt"
         "../syntax/parser.rkt"
         "../syntax/word-expand.rkt"
         "compile.rkt"
         "transform.rkt"
         "host.rkt"
         "io.rkt"
         "../posix/builtins.rkt")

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
     (define binding entry)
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
        ;; Command handlers receive arguments excluding the command name.
        ;; Every command-spec kind compiles through compile-command-spec.
        (define handler (compile-command-spec spec rctx))
        (handler (cdr argv) ctx1)])]))

(define (eval-source-in-ctx ctx source)
  (define comp
    (cond
      [(string? source) (source->computation source)]
      [else (program->computation source)]))
  (run-comp comp ctx))

;; Execute an explicit computation/command-spec source value.
;; Run the EXIT trap at the top-level boundary (natural script completion,
;; errexit, or a special-builtin error).  Explicit `exit` already ran and
;; cleared the trap in builtin-exit, so the call there is a no-op.  Restore the
;; original exit status unless the trap itself calls `exit`.
(define (run-exit-trap/final ctx code)
  (with-handlers
      ([shell-exit?
        (λ (e)
          (define c (shell-exit-ctx e))
          (define new-code (shell-exit-code e))
          (values (sh-ctx-with-status c new-code) new-code))])
    (define ctx-after (run-exit-trap ctx code))
    (values (sh-ctx-with-status ctx-after code) code)))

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
      ([readonly-error?
        (λ (e)
          (io-write-err io (format "magicsh: ~a\n" (exn-message e)))
          (values cfg rt 2 '()))]
       [shell-exit?
        (λ (e)
          (define c (shell-exit-ctx e))
          (define code (shell-exit-code e))
          (define-values (c* final-code) (run-exit-trap/final c code))
          (values (sh-ctx-config c*)
                  (sh-ctx-runtime c*)
                  final-code
                  (append (sh-ctx-effects c*)
                          (list (effect 'shell/exit final-code)))))]
       [shell-expansion-error?
        (λ (e)
          (io-write-err io (format "magicsh: ~a\n" (exn-message e)))
          (values cfg rt (shell-expansion-error-status e) '()))]
       [shell-interrupted?
        (λ (e)
          (values cfg rt (+ 128 (shell-interrupted-signal e)) '()))])
    (define-values (ctx* status)
      (run-comp (normalize-comp comp) ctx0))
    (define-values (ctx-final final-status)
      (run-exit-trap/final ctx* status))
    (values (sh-ctx-config ctx-final)
            (sh-ctx-runtime ctx-final)
            final-status
            (sh-ctx-effects ctx-final))))

;; Public boundary used by shell/s-exp modes.
(define (run-source cfg rt rctx source
                    #:io [io (current-io)]
                    #:host [host default-host])
  (define-values (comp parse-error)
    (cond
      [(string? source)
       (with-handlers ([exn:fail?
                        (λ (e) (values #f e))])
         (values (program->computation (parse-shell source)) #f))]
      [else (values (normalize-comp source) #f)]))
  (cond
    [parse-error
     ;; Shell syntax errors are shell output, not project notices.
     (io-write-err io
                   (format "magicsh: ~a\n" (exn-message parse-error)))
     (values cfg rt 2 '())]
    [else
     (run-command cfg rt rctx comp #:io io #:host host)]))
