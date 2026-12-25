#lang racket

;;; magicsh/repl/api.rkt - repl definition/binding forms
;;;
;;; Loaded into the session namespace alongside exec/user-api.rkt so these are real
;;; Racket bindings that can be used in any expression position:
;;;
;;;   (define-sh (name param ...) body ...)   ; returns sh-def-value
;;;   (define-sh name body ...)               ; zero-param shorthand
;;;   (define-sh name (lambda (params ...) body ...))
;;;
;;;   (define-sh-lambda (name param ...) body ...)
;;;   (define-sh-lambda name (lambda (params ...) body ...))
;;;     ; same definition/binding semantics as define-sh, but the body is a
;;;     ; pure Racket function whose return value is lifted automatically
;;;     ; (string/bytes/char => stdout, integer/boolean => status, void => 0,
;;;     ; (values status output) => status + stdout, or sh-comp/procedure).
;;;
;;;   (bind-shell-command "shell-name" target)
;;;   (unbind-shell-command "shell-name")
;;;   (set-command-doc! target doc)
;;;     ; attach a simple doc string to a command definition or shell binding.
;;;     ; target may be a shell name string, definition symbol, or sh-def-value.
;;;     ; Newlines in doc are preserved as doc lines.  The string is stored in
;;;     ; command-spec meta inside config-env (so it travels with env
;;;     ; overlays/snapshots), not in a global docs registry.
;;;   (remove-command-doc! target)
;;;     ; remove the custom doc string from that command.
;;;
;;; `define-sh` writes the definition into config-env.command-defs, binds the
;;; repl name to a callable sh-def-value handle, and returns that handle.
;;; `bind-shell-command` accepts a sh-def-value handle, a definition symbol,
;;; a command-ref, or a command-spec (captured by value):
;;;
;;;   (define greet (define-sh (greet who) (sh-cmd "echo" who)))
;;;   (bind-shell-command "greet-who" greet)
;;;   (bind-shell-command "greet-by-key" 'greet)
;;;   (bind-shell-command "ls-fixed" (make-external-spec "ls"))

(require racket/list
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/arg-spec.rkt"
         "../racket/context.rkt"
         "../exec/compile.rkt"
         "../exec/session-hook.rkt"
         "value.rkt")

(provide
 define-sh
 define-sh-lambda
 bind-shell-command
 unbind-shell-command
 set-command-doc!
 remove-command-doc!
 (struct-out sh-def-value))

(define (normalize-define-sh header body)
  (cond
    ;; (define-sh (name param ...) body ...)
    [(and (pair? header)
          (symbol? (car header))
          (andmap param-decl? (cdr header)))
     (values header body)]
    ;; (define-sh name (lambda (param ...) body ...))
    [(and (symbol? header)
          (= (length body) 1)
          (let ([lam (car body)])
            (and (pair? lam)
                 (eq? (car lam) 'lambda)
                 (pair? (cdr lam))
                 (list? (cadr lam))
                 (andmap param-decl? (cadr lam)))))
     (define lam (car body))
     (values (cons header (cadr lam)) (cddr lam))]
    ;; (define-sh name body ...) : zero-parameter shorthand
    [(symbol? header)
     (values (cons header '()) body)]
    [else
     (error 'define-sh
            "expected (define-sh (name params ...) body ...), (define-sh name body ...), or (define-sh name (lambda (params ...) body ...)); got header: ~s"
            header)]))

;; Called by the define-sh syntax macro with quoted header/body datums.
(define (%repl-define-sh-form header body)
  (define-values (full-header body*) (normalize-define-sh header body))
  (define name (if (symbol? full-header) full-header (car full-header)))
  (define-values (cfg _rt rctx) (call-env-hook))
  (define cfg1 (apply config-env-define-sh cfg full-header body*))
  (define spec (config-env-def cfg1 name))
  ;; Compile before committing so invalid parameter declarations do not
  ;; partially update the session config.
  (define proc (compile-sh-def-proc (command-spec-payload spec) rctx))
  (call-config-set-hook cfg1)
  (define value (sh-def-value name spec proc))
  ;; Bind the repl name to the callable definition handle (like define).
  (namespace-set-variable-value! name value #f (current-namespace))
  (call-effect-hook 'config/define-sh name)
  value)

;; Called by the define-sh-lambda syntax macro.  The lambda body is wrapped
;; with racket-command-comp so a plain Racket return value is sufficient:
;; users do not write make-comp themselves.  The stored sh-def source still
;; contains only source data plus the adapter symbol exported by exec/api,
;; so snapshots remain portable and closures never enter config-env.
(define (%repl-define-sh-lambda-form header body)
  (define-values (full-header body*) (normalize-define-sh header body))
  (when (null? body*)
    (error 'define-sh-lambda "at least one body form is required"))
  (define name (car full-header))
  ;; The outer sh-def lambda already binds the declared parameters; the inner
  ;; thunk simply closes over those bound values when the command runs.
  (define wrapped-body
    `((racket-command-comp
       (lambda () ,@body*)
       ,(symbol->string name))))
  (%repl-define-sh-form full-header wrapped-body))

(define-syntax define-sh
  (syntax-rules ()
    [(_ header body ...)
     (%repl-define-sh-form (quote header) (quote (body ...)))]))

(define-syntax define-sh-lambda
  (syntax-rules ()
    [(_ header body ...)
     (%repl-define-sh-lambda-form (quote header) (quote (body ...)))]))

(define (bind-target-ref who target)
  (cond
    [(sh-def-value? target) (def-ref (sh-def-value-name target))]
    [(symbol? target) (def-ref target)]
    [(command-ref? target) target]
    [(command-spec? target) (capture-ref target)]
    [else
     (error who
            "expected a sh-def-value, definition symbol, command-ref, or command-spec; got: ~s"
            target)]))

;; Symmetric session mutation boundary: run one pure config-env transition,
;; install the result, record the effect, and return void.
(define (mutate-config! update-config effect-kind detail)
  (define-values (cfg _rt _rctx) (call-env-hook))
  (define cfg* (update-config cfg))
  (call-config-set-hook cfg*)
  (call-effect-hook effect-kind detail)
  (void))

(define (bind-shell-command name target)
  (unless (string? name)
    (error 'bind-shell-command
           "expected shell command name string, got: ~s" name))
  (define ref (bind-target-ref 'bind-shell-command target))
  (mutate-config! (λ (cfg) (config-env-bind-shell-command cfg name ref))
                  'config/bind-shell-command name))

(define (unbind-shell-command name)
  (unless (string? name)
    (error 'unbind-shell-command
           "expected shell command name string, got: ~s" name))
  (mutate-config! (λ (cfg) (config-env-unbind-shell-command cfg name))
                  'config/unbind-shell-command name))

(define (normalize-doc-target who target)
  (cond
    [(sh-def-value? target) (sh-def-value-name target)]
    [(or (symbol? target) (string? target)) target]
    [else
     (error who
            "expected a shell command name string, definition symbol, or sh-def-value; got: ~s"
            target)]))

(define (set-command-doc! target doc)
  (define target* (normalize-doc-target 'set-command-doc! target))
  (mutate-config! (λ (cfg) (config-env-set-command-doc cfg target* doc))
                  'config/set-command-doc target*))

(define (remove-command-doc! target)
  (define target* (normalize-doc-target 'remove-command-doc! target))
  (mutate-config! (λ (cfg) (config-env-remove-command-doc cfg target*))
                  'config/remove-command-doc target*))

