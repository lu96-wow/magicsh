#lang racket

;;; rebuild/magicsh/posix/builtins/misc.rkt
;;;
;;; POSIX utilities without standalone state modules: readonly, times, hash.

(require racket/list
         racket/string
         "../../env/config.rkt"
         "../../env/runtime.rkt"
         "../../env/effective.rkt"
         "../../exec/context.rkt"
         "../../exec/assign.rkt"
         "../../exec/resolve.rkt"
         "../common.rkt"
         "../state.rkt")

(provide builtin-readonly builtin-times builtin-hash)

(define (builtin-readonly argv ctx)
  (cond
    [(null? argv)
     (define cfg (sh-ctx-config ctx))
     (for ([name (in-list (config-env-readonly-vars cfg))])
       (define raw (config-env-var-entry cfg name))
       (write-out ctx
                  (cond
                    [(and raw (not (config-tombstone? raw)))
                     (format "readonly ~a=~a\n" name raw)]
                    [else (format "readonly ~a\n" name)])))
     (values ctx 0)]
    [else
     (define rt (sh-ctx-runtime ctx))
     (define-values (cfg ok?)
       (for/fold ([cfg (sh-ctx-config ctx)] [ok? #t])
                 ([arg (in-list argv)])
         (define m (regexp-match name=value-rx arg))
         (cond
           [m
            (define name (cadr m))
            (define value (caddr m))
            (cond
              [(not (regexp-match? name-only-rx name))
               (write-err ctx (format "readonly: invalid name: ~a\n" arg))
               (values cfg #f)]
              [else
               (with-handlers
                   ([readonly-error?
                     (λ (e)
                       (write-err ctx (readonly-error-message e "readonly"))
                       (values cfg #f))])
                 (define cfg1 (assign-var cfg rt name value))
                 (values (config-env-set-readonly-var cfg1 name) ok?))])]
           [(regexp-match? name-only-rx arg)
            (values (config-env-set-readonly-var cfg arg) ok?)]
           [else
            (write-err ctx (format "readonly: invalid name: ~a\n" arg))
            (values cfg #f)])))
     (define ctx* (sh-ctx-with-config ctx cfg))
     (if ok?
         (values (sh-ctx-add-effect ctx* 'config/readonly argv) 0)
         (special-fail ctx* 2 1))]))

(define (format-times-ms ms)
  (define m (quotient ms 60000))
  (define rem (- ms (* m 60000)))
  (define s (quotient rem 1000))
  (define frac (modulo rem 1000))
  (format "~am~a.~a~as" m s
          (make-string (max 0 (- 3 (string-length (number->string frac)))) #\0)
          frac))

(define (builtin-times _argv ctx)
  (define user-ms (current-process-milliseconds))
  (write-out ctx (format "~a ~a\n" (format-times-ms user-ms)
                         (format-times-ms 0)))
  (write-out ctx (format "~a ~a\n" (format-times-ms 0)
                         (format-times-ms 0)))
  (values ctx 0))

(define (builtin-hash argv ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define table (runtime-env-hash-table rt))
  (cond
    [(null? argv)
     (for ([p (in-list (sort (hash->list table)
                             string<? #:key (λ (x) (car x))))])
       (write-out ctx (format "~a=~a\n" (car p) (cdr p))))
     (values ctx 0)]
    [(and (= (length argv) 1) (string=? (car argv) "-r"))
     (define rt* (runtime-env-clear-hash-table rt))
     (values (sh-ctx-with-runtime ctx rt*) 0)]
    [else
     (define env (effective-process-env cfg rt))
     (define cwd (runtime-env-cwd rt))
     (define-values (table* ok?)
       (for/fold ([tbl table] [ok? #t]) ([name (in-list argv)])
         (define exe (resolve-executable name env cwd))
         (cond
           [exe (values (hash-set tbl name exe) ok?)]
           [else
            (write-err ctx (format "hash: ~a: not found\n" name))
            (values tbl #f)])))
     (define rt* (runtime-env-with-hash-table rt table*))
     (values (sh-ctx-with-runtime ctx rt*) (if ok? 0 127))]))
