#lang racket

;;; rebuild/magicsh/sexp/evaluator.rkt
;;;
;;; Persistent s-expression evaluator:
;;;
;;;   (eval-sexp-source config-env runtime-env racket-context source
;;;                     #:io io #:host host)
;;;     -> (values config-env' runtime-env' status values effects)
;;;
;;; Top-level shell configuration forms are interpreted explicitly:
;;;   (define-sh (name params ...) body ...)
;;;   (define-sh name body ...)
;;;   (define-sh name (lambda (params ...) body ...))
;;;   (bind-shell-command "shell-name" def-symbol)
;;;   (unbind-shell-command "shell-name")
;;;
;;; Everything else is evaluated as Racket in the racket-context namespace.
;;; Therefore ordinary `define` / `require` only mutate racket-context and do
;;; not affect config-env / runtime-env snapshots.  Inside evaluated Racket
;;; expressions, `(sh-run comp)` uses a session-local parameter hook to run
;;; through the explicit run-source boundary and thread config/runtime back.

(require racket/list
         racket/string
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../exec/runner.rkt"
         "../exec/compile.rkt"
         "../exec/io.rkt"
         "../exec/host.rkt"
         "../exec/effect.rkt"
         "../exec/session-hook.rkt")

(provide
 sexp-source->forms
 eval-sexp-source)

(define (sexp-source->forms source)
  (unless (string? source)
    (error 'sexp-source->forms "expected string, got: ~s" source))
  (define in (open-input-string source))
  (parameterize ([read-accept-reader #t])
    (let loop ([acc '()])
      (define v (read in))
      (if (eof-object? v)
          (reverse acc)
          (loop (cons v acc))))))

(define (config-special-form? form)
  (and (pair? form)
       (symbol? (car form))
       (memq (car form)
             '(define-sh bind-shell-command unbind-shell-command))))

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

(define (normalize-define-sh-form form)
  (define rest (cdr form))
  (cond
    ;; (define-sh (name param ...) body ...)
    [(and (pair? rest)
          (pair? (car rest))
          (symbol? (caar rest))
          (andmap symbol? (cdar rest)))
     (values (car rest) (cdr rest))]
    ;; (define-sh name (lambda (param ...) body ...))
    [(and (pair? rest)
          (symbol? (car rest))
          (pair? (cdr rest))
          (null? (cddr rest))
          (let ([lam (cadr rest)])
            (and (pair? lam)
                 (eq? (car lam) 'lambda)
                 (pair? (cdr lam))
                 (list? (cadr lam))
                 (andmap symbol? (cadr lam)))))
     (define name (car rest))
     (define lam (cadr rest))
     (values (cons name (cadr lam)) (cddr lam))]
    ;; (define-sh name body ...) : zero-parameter definition shorthand, e.g.
    ;; (define-sh lsgrep (shell-parse "ls -a | grep ."))
    [(and (pair? rest)
          (symbol? (car rest))
          (pair? (cdr rest)))
     (values (cons (car rest) '()) (cdr rest))]
    [else
     (error 'define-sh
            "expected (define-sh (name params ...) body ...), (define-sh name body ...), or (define-sh name (lambda (params ...) body ...)); got: ~s"
            form)]))

(define (eval-sexp-source cfg rt rctx source
                          #:io [io (current-io)]
                          #:host [host default-host])
  (unless (config-env? cfg)
    (error 'eval-sexp-source "expected config-env, got: ~s" cfg))
  (unless (runtime-env? rt)
    (error 'eval-sexp-source "expected runtime-env, got: ~s" rt))
  (unless (racket-context? rctx)
    (error 'eval-sexp-source "expected racket-context, got: ~s" rctx))
  (ensure-racket-api! rctx)

  (define ns (racket-context-namespace rctx))
  (define cfg-box (box cfg))
  (define rt-box (box rt))
  (define fx-box (box '()))

  (define (record-effect! kind detail)
    (set-box! fx-box
              (append (unbox fx-box) (list (effect kind detail)))))

  ;; Session-local execution hook used by (sh-run ...) in evaluated code.
  (define (run-hook spec #:io [io* #f] #:host [host* #f])
    (define-values (cfg1 rt1 status fx)
      (run-source (unbox cfg-box) (unbox rt-box) rctx spec
                  #:io (or io* io)
                  #:host (or host* host)))
    (set-box! cfg-box cfg1)
    (set-box! rt-box rt1)
    (unless (null? fx)
      (set-box! fx-box (append (unbox fx-box) fx)))
    status)

  (define (env-hook)
    (values (unbox cfg-box) (unbox rt-box) rctx))

  (define (config-set-hook cfg)
    (unless (config-env? cfg)
      (error 'env-use "expected config-env, got: ~s" cfg))
    (set-box! cfg-box cfg)
    cfg)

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
                   [current-input-port in-port]
                   [current-output-port out-port]
                   [current-error-port err-port])
      (eval form ns)))

  (define (handle-define-sh form)
    (define-values (header body) (normalize-define-sh-form form))
    (define cfg1
      (apply config-env-define-sh (unbox cfg-box) header body))
    (set-box! cfg-box cfg1)
    (define name (if (symbol? header) header (car header)))
    (define spec (config-env-def cfg1 name))
    ;; Compile once in this racket-context and expose the s-exp callable in
    ;; the namespace; shell binding still requires bind-shell-command.
    (define proc (compile-sh-def-proc (command-spec-payload spec) rctx))
    (namespace-set-variable-value! name proc #f ns)
    (record-effect! 'config/define-sh name)
    (void))

  (define (handle-bind-shell-command form)
    (define rest (cdr form))
    (unless (and (= (length rest) 2)
                 (string? (car rest)))
      (error 'bind-shell-command
             "expected (bind-shell-command \"name\" target): ~s"
             form))
    (define name (car rest))
    (define target-form (cadr rest))
    (define target
      (cond
        ;; (bind-shell-command "greet-who" greet) -> follow def key `greet`
        [(symbol? target-form) target-form]
        [(and (pair? target-form)
              (eq? (car target-form) 'quote)
              (= (length target-form) 2)
              (symbol? (cadr target-form)))
         (cadr target-form)]
        [else
         (define v (racket-eval target-form))
         (cond
           [(or (command-spec? v) (command-ref? v)) v]
           [else
            (error 'bind-shell-command
                   "target must be a definition symbol or command-spec/ref; got: ~s"
                   v)])]))
    (define cfg1
      (config-env-bind-shell-command (unbox cfg-box) name target))
    (set-box! cfg-box cfg1)
    (record-effect! 'config/bind-shell-command name)
    (void))

  (define (handle-unbind-shell-command form)
    (define rest (cdr form))
    (unless (and (= (length rest) 1)
                 (string? (car rest)))
      (error 'unbind-shell-command
             "expected (unbind-shell-command \"name\"): ~s"
             form))
    (define cfg1
      (config-env-unbind-shell-command (unbox cfg-box) (car rest)))
    (set-box! cfg-box cfg1)
    (record-effect! 'config/unbind-shell-command (car rest))
    (void))

  (define (handle-config-special form)
    (case (car form)
      [(define-sh) (handle-define-sh form)]
      [(bind-shell-command) (handle-bind-shell-command form)]
      [(unbind-shell-command) (handle-unbind-shell-command form)]
      [else (error 'eval-sexp-source "unknown special form: ~s" (car form))]))

  ;; Top-level Racket require: evaluate it in the session namespace, then
  ;; record its dependencies in racket-context.requires (and bump the compile
  ;; generation) so docs lookup knows the session modules and cached command
  ;; handlers rebuild against the new bindings.
  (define (handle-require-form form)
    (racket-eval form)
    (for ([dep (in-list (require-form-deps form))])
      (racket-context-add-require! rctx dep)
      (record-effect! 'racket/require dep))
    (void))

  (define forms
    (with-handlers
        ([exn:fail? (λ (e)
                      (io-write-err io
                                    (format "read error: ~a\n"
                                            (exn-message e)))
                      'read-error)])
      (sexp-source->forms source)))

  (cond
    [(eq? forms 'read-error)
     (values cfg rt 1 '() '())]
    [else
     (let loop ([remaining forms] [results '()])
       (cond
         [(null? remaining)
          (define cfg* (unbox cfg-box))
          (define rt* (unbox rt-box))
          (values cfg* rt*
                  (runtime-env-status rt*)
                  (reverse results)
                  (unbox fx-box))]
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
                      [(config-special-form? form) (handle-config-special form)]
                      [(require-form? form) (handle-require-form form)]
                      [else (racket-eval form)]))))
          (cond
            [(eq? (car outcome) 'error)
             (define cfg* (unbox cfg-box))
             (define rt* (runtime-env-with-status (unbox rt-box) 1))
             (values cfg* rt* 1 (reverse results) (unbox fx-box))]
            [else
             (loop (cdr remaining) (cons (cdr outcome) results))])]))]))
