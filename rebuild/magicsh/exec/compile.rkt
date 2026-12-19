#lang racket

;;; rebuild/magicsh/exec/compile.rkt
;;;
;;; Compile a serializable command-spec into an executable handler
;;;   handler : (argv listof string, sh-ctx) -> (values sh-ctx status)
;;;
;;; Compilation is cached in racket-context (session-side), never stored in
;;; config-env.  sh-def bodies are evaluated as s-expressions in the current
;;; racket-context namespace, so Racket-side references resolve there while
;;; the snapshot only stores the source form.

(require racket/runtime-path
         racket/set
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../env/racket-context.rkt"
         "../env/process-env.rkt"
         "../sexp/api.rkt"
         "builtins.rkt"
         "computation.rkt"
         "transform.rkt"
         "context.rkt"
         "host.rkt"
         "io.rkt"
         "effect.rkt")

(provide
 compile-command-spec
 compile-sh-def-proc
 ensure-racket-api!)

(define-runtime-path api-path "../sexp/api.rkt")
(define-runtime-path forms-path "../sexp/forms.rkt")
(define-runtime-path run-path "../sexp/run.rkt")
(define-runtime-path session-hook-path "session-hook.rkt")
(define-runtime-path computation-path "computation.rkt")
(define-runtime-path context-path "context.rkt")
(define-runtime-path io-path "io.rkt")
(define-runtime-path host-path "host.rkt")
(define-runtime-path effect-path "effect.rkt")
(define-runtime-path config-path "../env/config.rkt")
(define-runtime-path command-spec-path "../env/command-spec.rkt")
(define-runtime-path runtime-path "../env/runtime.rkt")
(define-runtime-path racket-context-path "../env/racket-context.rkt")
(define-runtime-path process-path "../env/process-env.rkt")

(define (path->module-spec p)
  `(file ,(path->string (simplify-path p))))

(define api-module-spec (path->module-spec api-path))

(define attached-module-specs
  (map path->module-spec
       (list api-path forms-path run-path session-hook-path
             computation-path context-path
             io-path host-path effect-path config-path command-spec-path
             runtime-path racket-context-path process-path)))

;; Attach the host's already-loaded module instances into the racket-context
;; namespace so sh-def bodies share sh-comp/sh-ctx struct types with the
;; runner instead of instantiating duplicate module copies.
(define (ensure-racket-api! rctx)
  (unless (racket-context-cache-ref rctx 'api-prepared #f)
    (define ns (racket-context-namespace rctx))
    (for ([spec (in-list attached-module-specs)])
      (with-handlers ([exn? void])
        (namespace-attach-module (current-namespace) spec ns)))
    (with-handlers
        ([exn? (λ (e)
                 (error 'ensure-racket-api!
                        "failed to install s-expression API in racket-context: ~a"
                        (exn-message e)))])
      (eval `(require ,api-module-spec) ns))
    (racket-context-cache-set! rctx 'api-prepared #t))
  rctx)

;; ── sh-def compilation ────────────────────────────────────────────────

(define (sh-def-expression src)
  (define body (sh-def-source-body src))
  (when (null? body)
    (error 'compile-sh-def-proc "sh-def has empty body: ~s" src))
  (define body-expr
    (if (= (length body) 1)
        (car body)
        `(sh-seq ,@body)))
  `(lambda ,(sh-def-source-params src) ,body-expr))

;; Returns a procedure (argv-after-command-name) -> shell computation.
(define (compile-sh-def-proc src rctx)
  (unless (sh-def-source? src)
    (error 'compile-sh-def-proc "expected sh-def-source, got: ~s" src))
  (ensure-racket-api! rctx)
  (define cache-key
    (list 'sh-def-proc src (racket-context-generation rctx)))
  (or (racket-context-cache-ref rctx cache-key #f)
      (let* ([ns (racket-context-namespace rctx)]
             [expr (sh-def-expression src)]
             [proc (eval expr ns)])
        (racket-context-cache-set! rctx cache-key proc)
        proc)))

(define (sh-def-handler spec rctx)
  (define src (command-spec-payload spec))
  (define proc (compile-sh-def-proc src rctx))
  (define params (sh-def-source-params src))
  (λ (args ctx)
    (cond
      [(not (= (length args) (length params)))
       (io-write-err (sh-ctx-io ctx)
                     (format "~a: expected ~a argument(s), got ~a\n"
                             (sh-def-source-name src)
                             (length params)
                             (length args)))
       (values ctx 2)]
      [else
       (define comp (apply proc args))
       (run-comp comp ctx)])))

;; ── command-spec compilation ──────────────────────────────────────────

(define (external-handler spec)
  (define program (command-spec-payload spec))
  (λ (args ctx)
    (define spawn-argv (cons program args))
    (define cfg (sh-ctx-config ctx))
    (define rt (sh-ctx-runtime ctx))
    (define env (effective-process-env cfg rt))
    (define cwd (runtime-env-cwd rt))
    (define host (sh-ctx-host ctx))
    (define status
      ((host-spawn-external host)
       spawn-argv env cwd (sh-ctx-io ctx)))
    (define ctx*
      (sh-ctx-add-effect ctx 'process/spawn spawn-argv))
    (values ctx* status)))

(define (alias-target-spec target cfg)
  (cond
    [(symbol? target) (config-env-def cfg target)]
    [(command-ref? target) (config-env-resolve-ref cfg target)]
    [(command-spec? target) target]
    [else
     (error 'alias-handler "invalid alias target: ~s" target)]))

(define (alias-handler spec rctx)
  (define target (command-spec-payload spec))
  (λ (args ctx)
    (define resolved (alias-target-spec target (sh-ctx-config ctx)))
    (cond
      [(not resolved)
       (io-write-err (sh-ctx-io ctx)
                     (format "~a: alias target is missing\n"
                             (command-spec-name spec)))
       (values ctx 127)]
      [else
       (define handler (compile-command-spec resolved rctx))
       (handler args ctx)])))

(define (builtin-handler-for spec)
  (define id (command-spec-payload spec))
  (define h (and (symbol? id) (builtin-handler id)))
  (unless h
    (error 'compile-command-spec "unknown builtin id: ~s" id))
  h)

(define (compile-command-spec spec rctx)
  (unless (command-spec? spec)
    (error 'compile-command-spec "expected command-spec, got: ~s" spec))
  (define cache-key
    (list 'command-handler spec (racket-context-generation rctx)))
  (or (racket-context-cache-ref rctx cache-key #f)
      (let ([handler
             (case (command-spec-kind spec)
               [(builtin) (builtin-handler-for spec)]
               [(external) (external-handler spec)]
               [(sh-def) (sh-def-handler spec rctx)]
               [(shell-function) (shell-function-spec->handler spec)]
               [(alias) (alias-handler spec rctx)]
               [(composition)
                (error 'compile-command-spec
                       "command kind composition is not implemented in the rebuild scaffold: ~s"
                       spec)]
               [else
                (error 'compile-command-spec
                       "unknown command kind: ~s"
                       (command-spec-kind spec))])])
        (racket-context-cache-set! rctx cache-key handler)
        handler)))
