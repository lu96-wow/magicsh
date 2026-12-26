#lang racket

;;; magicsh/repl/evaluator.rkt
;;;
;;; Persistent s-expression evaluator:
;;;
;;;   (eval-repl-source config-env runtime-env racket-context source
;;;                     #:io io #:host host)
;;;     -> (values config-env' runtime-env' status values effects)
;;;
;;; Top-level `require` forms are handled explicitly so module dependencies
;;; are recorded in racket-context.  Everything else is evaluated as Racket
;;; in the racket-context namespace; `repl/api.rkt` is attached there and
;;; supplies the define-sh macro plus bind-shell-command / unbind-shell-command
;;; functions (usable in any expression position).  Ordinary `define` /
;;; `require` only mutate racket-context and do not affect config-env /
;;; runtime-env snapshots.  Inside evaluated Racket expressions, `(sh-run
;;; comp)` uses a session-local parameter hook to run through the explicit
;;; run-source boundary and thread config/runtime back.

(require racket/list
         racket/runtime-path
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../racket/local-docs.rkt"
         "../exec/runner.rkt"
         "../exec/compile.rkt"
         "../exec/io.rkt"
         "../exec/host.rkt"
         "../exec/effect.rkt"
         "../exec/session-hook.rkt"
         "api.rkt"
         "prompt-api.rkt")

(provide
 repl-source->forms
 eval-repl-source)

(define (repl-source->forms source)
  (unless (string? source)
    (error 'repl-source->forms "expected string, got: ~s" source))
  (define in (open-input-string source))
  (parameterize ([read-accept-reader #t])
    (let loop ([acc '()])
      (define v (read in))
      (if (eof-object? v)
          (reverse acc)
          (loop (cons v acc))))))

(define (require-form? form)
  (and (pair? form)
       (eq? (car form) 'require)))

;; Normalize one require spec into serializable dependency descriptions for
;; racket-context.requires (used by docs lookup and cache invalidation).
(define (require-spec-deps spec)
  (cond
    [(symbol? spec) (list spec)]
    [(string? spec) (list spec)]
    [(and (pair? spec) (symbol? (car spec)))
     (case (car spec)
       [(prefix-in)
        ;; (prefix-in prefix-id module-path)
        (if (and (pair? (cdr spec)) (pair? (cddr spec)))
            (require-spec-deps (caddr spec))
            '())]
       [(only-in rename-in except-in only-meta-in)
        (if (pair? (cdr spec))
            (require-spec-deps (cadr spec))
            '())]
       [(for-syntax for-label for-template)
        (if (pair? (cdr spec))
            (require-spec-deps (cadr spec))
            '())]
       [(for-meta)
        (define rest (cdr spec))
        (define deps (if (and (pair? rest) (exact-integer? (car rest)))
                         (cdr rest)
                         rest))
        (append-map require-spec-deps deps)]
       [(and)
        (append-map require-spec-deps (cdr spec))]
       [else (list spec)])]
    [else (list spec)]))

(define (require-form-deps form)
  (append-map require-spec-deps (cdr form)))

;; Attach the repl definition/binding API (define-sh macro, bind/unbind
;; functions) into the session namespace after exec/api has been loaded.
(define-runtime-path repl-api-path "api.rkt")
(define-runtime-path prompt-api-path "prompt-api.rkt")
(define repl-api-module-spec
  `(file ,(path->string (simplify-path repl-api-path))))
(define prompt-api-module-spec
  `(file ,(path->string (simplify-path prompt-api-path))))

(define (ensure-repl-api! rctx)
  (unless (racket-context-cache-ref rctx 'repl-api-prepared #f)
    (define ns (racket-context-namespace rctx))
    (namespace-attach-module (current-namespace) repl-api-module-spec ns)
    (namespace-attach-module (current-namespace) prompt-api-module-spec ns)
    (eval `(require ,repl-api-module-spec) ns)
    (eval `(require ,prompt-api-module-spec) ns)
    (racket-context-cache-set! rctx 'repl-api-prepared #t))
  rctx)

;; Immutable evaluator state threaded through the evaluation loop.  Racket
;; eval may call `(sh-run ...)` at arbitrary points, so the boundary needs a
;; single cell holding the current immutable state value; all updates go
;; through the pure transitions below.
(struct eval-state (config runtime effects-rev) #:transparent)

(define (make-eval-state config runtime)
  (eval-state config runtime '()))

(define (eval-state-with-config st cfg)
  (struct-copy eval-state st [config cfg]))

(define (eval-state-with-runtime st rt)
  (struct-copy eval-state st [runtime rt]))

(define (eval-state-effects st)
  (effect-log->list (eval-state-effects-rev st)))

(define (eval-state-add-effects st fx)
  (if (null? fx)
      st
      (struct-copy eval-state st
                   [effects-rev
                    (effect-log-add-many (eval-state-effects-rev st) fx)])))

(define (eval-repl-source cfg rt rctx source
                          #:io [io (current-io)]
                          #:host [host default-host])
  (unless (config-env? cfg)
    (error 'eval-repl-source "expected config-env, got: ~s" cfg))
  (unless (runtime-env? rt)
    (error 'eval-repl-source "expected runtime-env, got: ~s" rt))
  (unless (racket-context? rctx)
    (error 'eval-repl-source "expected racket-context, got: ~s" rctx))
  (ensure-racket-api! rctx)
  (ensure-repl-api! rctx)

  (define ns (racket-context-namespace rctx))
  (define session-cell (box (make-eval-state cfg rt)))

  (define (current-state) (unbox session-cell))
  (define (commit-state! st)
    (set-box! session-cell st)
    st)
  (define (update-state! proc)
    (commit-state! (proc (current-state))))
  (define (set-config! cfg)
    (update-state! (λ (st) (eval-state-with-config st cfg)))
    cfg)
  (define (record-effect! kind detail)
    (update-state! (λ (st)
                     (eval-state-add-effects st (list (effect kind detail))))))

  ;; Session-local execution hook used by (sh-run ...) in evaluated code.
  (define (run-hook spec #:io [io* #f] #:host [host* #f])
    (define st (current-state))
    (define-values (cfg1 rt1 status fx)
      (run-source (eval-state-config st) (eval-state-runtime st) rctx spec
                  #:io (or io* io)
                  #:host (or host* host)))
    (update-state!
     (λ (st*)
       (eval-state-add-effects
        (eval-state-with-runtime
         (eval-state-with-config st* cfg1)
         rt1)
        fx)))
    status)

  (define (env-hook)
    (define st (current-state))
    (values (eval-state-config st) (eval-state-runtime st) rctx))

  (define (config-set-hook cfg)
    (unless (config-env? cfg)
      (error 'env-use "expected config-env, got: ~s" cfg))
    (set-config! cfg))

  ;; Use the IO capability's ports for Racket-level current-*-port when
  ;; available, otherwise keep the ambient ports.
  (define in-port
    (let ([p (io-in-port io)])
      (if (and p (input-port? p)) p (current-input-port))))
  (define out-port
    (let ([p (io-out-port io)])
      (if (and p (output-port? p)) p (current-output-port))))
  (define err-port
    (let ([p (io-err-port io)])
      (if (and p (output-port? p)) p (current-error-port))))

  (define (racket-eval form)
    (parameterize ([current-namespace ns]
                   [current-session-hook run-hook]
                   [current-env-hook env-hook]
                   [current-config-set-hook config-set-hook]
                   [current-effect-hook
                    (λ (kind detail) (record-effect! kind detail))]
                   [current-input-port in-port]
                   [current-output-port out-port]
                   [current-error-port err-port])
      (eval form ns)))

  ;; Top-level Racket require: evaluate it in the session namespace, then
  ;; record its dependencies in racket-context.requires (and bump the compile
  ;; generation) so docs lookup knows the session modules and cached command
  ;; handlers rebuild against the new bindings.
  (define (handle-require-form form)
    (racket-eval form)
    (for ([dep (in-list (require-form-deps form))])
      (racket-context-add-require! rctx dep)
      (record-effect! 'racket/require dep))
    ;; Keep raw specs for completion/docs prefix-in / rename-in resolution.
    (racket-context-add-require-specs! rctx (cdr form))
    (void))

  (define forms
    (with-handlers
        ([exn:fail? (λ (e)
                      (io-write-err io
                                    (format "read error: ~a\n"
                                            (exn-message e)))
                      'read-error)])
      (repl-source->forms source)))

  (define (invalidate-completion-namespace-cache!)
    ;; The completion app caches namespace-mapped-symbols per racket-context;
    ;; any evaluated form may add bindings or require modules.
    (racket-context-cache-set! rctx 'racket-completion-namespace-symbols #f))

  (cond
    [(eq? forms 'read-error)
     (values cfg rt 1 '() '())]
    [else
     (let loop ([remaining forms] [results '()])
       (cond
         [(null? remaining)
          (define st (current-state))
          ;; Remember local Racket definition snippets for docs lookups in
          ;; later REPL submissions (runtime-only cache, not snapshot state).
          (with-handlers ([exn? void])
            (racket-context-record-local-defs!
             rctx (local-defs source)))
          (invalidate-completion-namespace-cache!)
          (values (eval-state-config st)
                  (eval-state-runtime st)
                  (runtime-env-status (eval-state-runtime st))
                  (reverse results)
                  (eval-state-effects st))]
         [else
          (define form (car remaining))
          (define outcome
            (with-handlers
                ([exn:fail? (λ (e)
                              (io-write-err io
                                            (format "~a\n" (exn-message e)))
                              (cons 'error #f))])
              (cons 'ok
                    (cond
                      [(require-form? form) (handle-require-form form)]
                      [else (racket-eval form)]))))
          (cond
            [(eq? (car outcome) 'error)
             (define st (current-state))
             (define rt* (runtime-env-with-status (eval-state-runtime st) 1))
             (invalidate-completion-namespace-cache!)
             (values (eval-state-config st) rt* 1
                     (reverse results) (eval-state-effects st))]
            [else
             (loop (cdr remaining) (cons (cdr outcome) results))])]))]))
