#lang racket

;;; magicsh/env/default.rkt
;;;
;;; Default shell configuration is not a privileged global table; it is just
;;; `empty-config-env` overlaid with core builtins and a few external commands.
;;; User/project configs can overlay or tombstone any of these entries.

(require "config.rkt"
         "command-spec.rkt"
         "../posix/builtin-meta.rkt"
         "../syntax/shell-lexicon.rkt")

(provide
 default-config-env
 default-command-defs
 default-shell-bindings)

(define (def name kind)
  (let* ([str (if (string? name) name (symbol->string name))]
         [sym (if (symbol? name) name (string->symbol name))])
    (cons sym
          (case kind
            [(builtin) (make-builtin-spec sym str
                                         #:meta (builtin-special-meta sym))]
            [(external) (make-external-spec str str)]
            [else (error 'default-config-env "unknown kind: ~a" kind)]))))

(define builtin-definitions
  (for/list ([name (in-list shell-builtin-names)])
    (def name 'builtin)))

(define external-definitions
  (list
   (def 'ls 'external)
   (def 'whoami 'external)))

(define definitions
  (append builtin-definitions external-definitions))

(define default-command-defs (make-immutable-hash definitions))

(define (binding-name sym)
  (symbol->string sym))

(define default-shell-bindings
  (make-immutable-hash
   (for/list ([entry (in-list definitions)])
     (define sym (car entry))
     (cons (binding-name sym) (def-ref sym)))))

(define default-config-env
  (config-env default-command-defs
              default-shell-bindings
              (hash)   ; var-table
              (hash)   ; export-table
              (hash))) ; metadata
