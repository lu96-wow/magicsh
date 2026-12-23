#lang racket

;;; rebuild/magicsh/env/default.rkt
;;;
;;; Default shell configuration is not a privileged global table; it is just
;;; `empty-config-env` overlaid with core builtins and a few external commands.
;;; User/project configs can overlay or tombstone any of these entries.

(require "config.rkt"
         "command-spec.rkt"
         "../posix/builtin-meta.rkt")

(provide
 default-config-env
 default-command-defs
 default-shell-bindings)

(define colon-id (string->symbol ":"))
(define bracket-id (string->symbol "["))
(define dot-id (string->symbol "."))

(define (def name kind)
  (let* ([str (if (string? name) name (symbol->string name))]
         [sym (if (symbol? name) name (string->symbol name))])
    (cons sym
          (case kind
            [(builtin) (make-builtin-spec sym str
                                         #:meta (builtin-special-meta sym))]
            [(external) (make-external-spec str str)]
            [else (error 'default-config-env "unknown kind: ~a" kind)]))))

(define definitions
  (list
   (def 'echo 'builtin)
   (def 'pwd 'builtin)
   (def 'cd 'builtin)
   (def 'export 'builtin)
   (def 'unset 'builtin)
   (def 'true 'builtin)
   (def 'false 'builtin)
   (def colon-id 'builtin)
   (def 'test 'builtin)
   (def bracket-id 'builtin)
   (def 'source 'builtin)
   (def dot-id 'builtin)
   (def 'eval 'builtin)
   (def 'set 'builtin)
   (def 'shift 'builtin)
   (def 'break 'builtin)
   (def 'continue 'builtin)
   (def 'return 'builtin)
   (def 'exit 'builtin)
   (def 'exec 'builtin)
   (def 'command 'builtin)
   (def 'read 'builtin)
   (def 'getopts 'builtin)
   (def 'umask 'builtin)
   (def 'readonly 'builtin)
   (def 'times 'builtin)
   (def 'hash 'builtin)
   (def 'printf 'builtin)
   (def 'trap 'builtin)
   (def 'alias 'builtin)
   (def 'unalias 'builtin)
   (def 'type 'builtin)
   (def 'help 'builtin)
   (def 'jobs 'builtin)
   (def 'fg 'builtin)
   (def 'bg 'builtin)
   (def 'wait 'builtin)
   (def 'kill 'builtin)
   (def 'ls 'external)
   (def 'whoami 'external)))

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
              (hash)   ; option-table
              (hash))) ; metadata
