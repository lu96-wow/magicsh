#lang racket

;;; magicsh/posix/builtins/alias.rkt
;;;
;;; POSIX `alias`/`unalias` handlers over the immutable alias table in
;;; runtime-env shell-state.

(require racket/list
         racket/string
         "../../exec/context.rkt"
         "../../env/warnings.rkt"
         "../../posix/options.rkt"
         "../alias.rkt"
         "../common.rkt")

(provide builtin-alias builtin-unalias)

(define (alias-valid-name? s)
  (and (string? s)
       (positive? (string-length s))
       (not (regexp-match? #px"[=\\s]" s))))

(define (alias-quote-value s)
  ;; Single-quote shell display with embedded single quotes escaped.
  (string-append "'" (string-replace s "'" "'\\''") "'"))

(define (builtin-alias argv ctx)
  (define rt (sh-ctx-runtime ctx))
  (define table (runtime-env-aliases rt))
  (cond
    [(null? argv)
     (for ([p (in-list (sort (hash->list table)
                             string<? #:key (λ (x) (car x))))])
       (write-out ctx (format "~a=~a\n" (car p)
                              (alias-quote-value (cdr p)))))
     (values ctx 0)]
    [else
     (define-values (rt* ok?)
       (for/fold ([rt rt] [ok? #t]) ([arg (in-list argv)])
         (define m (regexp-match #px"^([^=]+)=(.*)$" arg))
         (cond
           [m
            (define name (cadr m))
            (define value (caddr m))
            (if (alias-valid-name? name)
                (let ([old (runtime-env-alias-ref rt name)])
                  (when (shell-option-enabled? rt 'warn-overrides)
                    (for ([line (in-list
                                 (entry-override-warning-lines
                                  'alias 'aliases name old value))])
                      (write-err ctx line)))
                  (values (runtime-env-with-alias rt name value) ok?))
                (begin
                  (write-err ctx (format "alias: invalid name: ~a\n" name))
                  (values rt #f)))]
           [else
            (define found (runtime-env-alias-ref rt arg))
            (cond
              [found
               (write-out ctx (format "~a=~a\n" arg
                                      (alias-quote-value found)))
               (values rt ok?)]
              [else
               (write-err ctx (format "alias: ~a: not found\n" arg))
               (values rt #f)])])))
     (values (sh-ctx-with-runtime ctx rt*) (if ok? 0 1))]))

(define (builtin-unalias argv ctx)
  (define rt (sh-ctx-runtime ctx))
  (cond
    [(and (pair? argv) (string=? (car argv) "-a"))
     (values (sh-ctx-with-runtime ctx (runtime-env-clear-aliases rt)) 0)]
    [(null? argv)
     (write-err ctx "unalias: usage: unalias [-a] name...\n")
     (values ctx 2)]
    [else
     (define-values (rt* ok?)
       (for/fold ([rt rt] [ok? #t]) ([name (in-list argv)])
         (if (runtime-env-alias-ref rt name)
             (values (runtime-env-without-alias rt name) ok?)
             (begin
               (write-err ctx (format "unalias: ~a: not found\n" name))
               (values rt #f)))))
     (values (sh-ctx-with-runtime ctx rt*) (if ok? 0 1))]))
