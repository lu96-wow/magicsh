#lang racket

;;; rebuild/magicsh/posix/builtins/getopts.rkt
;;;
;;; POSIX `getopts OPTSTRING NAME [ARG...]` handler.  Option-string parsing is
;;; pure in posix/getopts.rkt; cursor state is threaded through shell-state.

(require racket/string
         "../../env/config.rkt"
         "../../env/runtime.rkt"
         "../../env/shell-state.rkt"
         "../../env/effective.rkt"
         "../../exec/context.rkt"
         "../../exec/assign.rkt"
         "../common.rkt"
         "../getopts.rkt")

(provide builtin-getopts)

(define (builtin-getopts argv ctx)
  (cond
    [(< (length argv) 2)
     (write-err ctx "getopts: usage: getopts optstring name [arg...]\n")
     (values ctx 2)]
    [else
     (define optstring (car argv))
     (define var-name (cadr argv))
     (define explicit-args (cddr argv))
     (cond
       [(not (regexp-match? name-only-rx var-name))
        (write-err ctx (format "getopts: invalid variable name: ~a\n" var-name))
        (values ctx 2)]
       [else
        (define cfg0 (sh-ctx-config ctx))
        (define rt0 (sh-ctx-runtime ctx))
        (define args (if (null? explicit-args)
                         (runtime-env-args rt0)
                         explicit-args))
        (define optind-str
          (or (shell-var-value cfg0 rt0 "OPTIND") "1"))
        (define optind
          (let ([n (string->number optind-str)])
            (if (and n (exact-integer? n) (>= n 1)) n 1)))
        (define cursor (runtime-env-getopts-cursor rt0))
        (define offset
          (if (and cursor
                   (= (getopts-cursor-optind cursor) optind))
              (getopts-cursor-offset cursor)
              0))
        (define-values (status assigns unsets next-ind next-off err-msg)
          (getopts-evaluate optstring var-name args optind offset))
        (when err-msg
          (write-err ctx (format "~a\n" err-msg)))
        (with-handlers
            ([readonly-error?
              (λ (e)
                (write-err ctx (readonly-error-message e "getopts"))
                (values ctx 2))])
          (define cfg1
            (for/fold ([cfg cfg0]) ([a (in-list assigns)])
              (assign-var cfg rt0 (car a) (cdr a))))
          (define cfg2
            (for/fold ([cfg cfg1]) ([name (in-list unsets)])
              (if (config-env-readonly? cfg name)
                  cfg
                  (config-env-unset-var cfg name))))
          (define cfg3
            (assign-var cfg2 rt0 "OPTIND" (number->string next-ind)))
          (define rt*
            (runtime-env-with-getopts-cursor
             rt0
             (getopts-cursor next-ind next-off)))
          (values (sh-ctx-with-config (sh-ctx-with-runtime ctx rt*) cfg3)
                  status))])]))
