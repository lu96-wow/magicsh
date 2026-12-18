#lang racket

;;; magicsh - s-exp REPL environment dependency configuration

(require racket/runtime-path)

(provide
 default-sexp-env-dependencies
 current-sexp-env-dependencies
 dependency->module-spec
 sexp-module-path builtins-module-path command-module-path)

(define-runtime-path sexp-module-path "api.rkt")
(define-runtime-path builtins-module-path "../builtins/registry.rkt")
(define-runtime-path command-module-path "../command.rkt")

;; Configurable dependency list for the s-exp REPL namespace.  Each item is:
;;   * a symbol collection module path: 'racket/base, 'racket/string, ...
;;   * 'magicsh/shell/sexp/api (replaced with this repo's api.rkt module)
;;   * 'magicsh/shell/builtins/registry (replaced with this repo's registry)
;;   * a string/path -> (file <path>)
;;   * any Racket module-path pair such as '(file "...") / '(lib ...)
(define default-sexp-env-dependencies
  (list 'racket/base 'racket
        'magicsh/shell/builtins/registry
        'magicsh/shell/sexp/api))

(define current-sexp-env-dependencies
  (make-parameter default-sexp-env-dependencies))

(define (dependency->module-spec dep)
  (cond
    [(eq? dep 'magicsh/shell/builtins/registry)
     `(file ,(path->string builtins-module-path))]
    [(eq? dep 'magicsh/shell/sexp/api)
     `(file ,(path->string sexp-module-path))]
    [(path? dep) `(file ,(path->string dep))]
    [(string? dep) `(file ,dep)]
    [(or (symbol? dep) (pair? dep)) dep]
    [else (error 'make-sexp-evaluator "invalid environment dependency: ~s" dep)]))
