#lang racket

;;; magicsh/posix/builtins/trap.rkt
;;;
;;; POSIX `trap` handler and EXIT-trap runner.  Trap normalization/state live
;;; in posix/traps.rkt (pure normalization + functional shell-state updates).

(require racket/list
         racket/string
         "../../exec/context.rkt"
         "../common.rkt"
         "../state.rkt"
         "../traps.rkt")

(provide builtin-trap run-exit-trap)

(define (trap-print ctx table conditions)
  (define selected
    (if (null? conditions)
        (sort (hash->list table)
              string<? #:key (λ (p) (car p)))
        (for/list ([c (in-list conditions)]
                   #:when (hash-has-key? table c))
          (cons c (hash-ref table c)))))
  (for ([e (in-list selected)])
    (write-out ctx (trap-format-entry e))))

(define (builtin-trap argv ctx)
  (define rt (sh-ctx-runtime ctx))
  (define table (runtime-env-traps rt))
  (define (set-trap args)
    (cond
      [(< (length args) 2)
       (write-err ctx "trap: action and condition required\n")
       (values ctx 2)]
      [else
       (define action (car args))
       (define conditions (cdr args))
       (define bad
         (for/first ([c (in-list conditions)]
                     #:unless (trap-normalize-condition c))
           c))
       (cond
         [bad
          (write-err ctx (format "trap: invalid signal: ~a\n" bad))
          (values ctx 1)]
         [else
          (define normalized
            (map trap-normalize-condition conditions))
          (define unsupported
            (for/first ([c (in-list normalized)]
                        #:unless (trap-supported-condition? c))
              c))
          (cond
            [unsupported
             (write-err ctx
                        (format "trap: unsupported signal: ~a\n" unsupported))
             (values ctx 1)]
            [else
             (define table*
               (if (string=? action "-")
                   (for/fold ([t table]) ([c (in-list normalized)])
                     (hash-remove t c))
                   (for/fold ([t table]) ([c (in-list normalized)])
                     (hash-set t c action))))
             (define rt* (runtime-env-with-traps rt table*))
             (values (sh-ctx-with-runtime ctx rt*) 0)])])]))
  (cond
    [(null? argv)
     (trap-print ctx table '())
     (values ctx 0)]
    [(string=? (car argv) "-l")
     (for ([row (in-list trap-signal-table)])
       (write-out ctx (format "~a) ~a\n" (car row) (cdr row))))
     (values ctx 0)]
    [(string=? (car argv) "-p")
     (define conditions
       (for/list ([s (in-list (cdr argv))])
         (or (trap-normalize-condition s) s)))
     (trap-print ctx table conditions)
     (values ctx 0)]
    [(string=? (car argv) "--")
     (if (null? (cdr argv))
         (begin (trap-print ctx table '()) (values ctx 0))
         (set-trap (cdr argv)))]
    [else (set-trap argv)]))

(define (run-exit-trap ctx code)
  (define rt (sh-ctx-runtime ctx))
  (define action (hash-ref (runtime-env-traps rt) "EXIT" #f))
  (cond
    [(not action) ctx]
    [(string=? action "") ctx]
    [else
     ;; Clear EXIT trap before running it so an explicit `exit` inside the
     ;; trap cannot recurse; propagate any new shell-exit it raises.
     (define rt* (runtime-env-remove-trap rt "EXIT"))
     (define ctx0 (sh-ctx-with-runtime (sh-ctx-with-status ctx code) rt*))
     (define-values (ctx* _status) (sh-ctx-eval-source ctx0 action))
     ctx*]))
