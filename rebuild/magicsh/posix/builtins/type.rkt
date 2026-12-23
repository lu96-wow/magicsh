#lang racket

;;; rebuild/magicsh/posix/builtins/type.rkt
;;;
;;; POSIX `type` utility over the current implementation subset: aliases,
;;; reserved words, shell builtins, shell functions/commands, and PATH files.

(require racket/list
         racket/string
         "../../env/command-spec.rkt"
         "../../env/effective.rkt"
         "../../env/runtime.rkt"
         "../../exec/context.rkt"
         "../../exec/lookup.rkt"
         "../../exec/resolve.rkt"
         "../alias.rkt"
         "../common.rkt")

(provide builtin-type)

(define reserved-keywords
  '("!" "{" "}" "case" "do" "done" "elif" "else" "esac" "fi" "for"
    "function" "if" "in" "then" "until" "while"))

(define (type-lookup cfg rt name)
  (define cwd (runtime-env-cwd rt))
  (define env (effective-process-env cfg rt))
  (cond
    [(member name reserved-keywords) (values 'keyword name)]
    [(runtime-env-alias-ref rt name) => (λ (v) (values 'alias v))]
    [else
     (define-values (kind detail) (classify-command cfg name))
     (case kind
       [(missing-command missing-def) (values 'missing name)]
       [(external)
        (define exe (resolve-executable detail env cwd))
        (if exe
            (values 'file exe)
            (values 'missing name))]
       [(in-process)
        (cond
          [(not (command-spec? detail)) (values 'missing name)]
          [else
           (case (command-spec-kind detail)
             [(builtin) (values 'builtin name)]
             [(shell-function) (values 'function name)]
             [(sh-def composition) (values 'shell-command name)]
             [else (values 'missing name)])])]
       [else (values 'missing name)])]))

(define (builtin-type argv ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define names
    (cond
      [(and (pair? argv) (string=? (car argv) "--")) (cdr argv)]
      [else argv]))
  (define ok?
    (for/fold ([ok? #t]) ([name (in-list names)])
      (define-values (kind detail) (type-lookup cfg rt name))
      (case kind
        [(keyword)
         (write-out ctx (format "~a is a shell keyword\n" name))
         ok?]
        [(alias)
         (write-out ctx (format "~a is an alias for ~a\n" name detail))
         ok?]
        [(builtin)
         (write-out ctx (format "~a is a shell builtin\n" name))
         ok?]
        [(function)
         (write-out ctx (format "~a is a shell function\n" name))
         ok?]
        [(shell-command)
         (write-out ctx (format "~a is a shell command\n" name))
         ok?]
        [(file)
         (write-out ctx (format "~a is ~a\n" name detail))
         ok?]
        [else
         (write-err ctx (format "type: ~a: not found\n" name))
         #f])))
  (values ctx (if ok? 0 1)))
