#lang racket

;;; rebuild/magicsh/posix/builtins/umask.rkt
;;;
;;; POSIX `umask` handler using pure octal/symbolic parsing from posix/umask.rkt
;;; and the umask field in runtime-env shell-state.

(require "../../env/runtime.rkt"
         "../../exec/context.rkt"
         "../common.rkt"
         "../umask.rkt")

(provide builtin-umask)

(define (builtin-umask argv ctx)
  (define rt (sh-ctx-runtime ctx))
  (define current (runtime-env-umask rt))
  (cond
    [(null? argv)
     (write-out ctx (string-append (format-umask current) "\n"))
     (values ctx 0)]
    [(and (pair? argv)
          (null? (cdr argv))
          (or (string=? (car argv) "-S") (string=? (car argv) "-p")))
     (write-out ctx (string-append (umask-symbolic-string current) "\n"))
     (values ctx 0)]
    [(and (= (length argv) 2) (or (string=? (car argv) "-S")
                                  (string=? (car argv) "-p")))
     (let ([mode (or (parse-octal-umask (cadr argv))
                     (with-handlers ([exn? (λ (_e) #f)])
                       (parse-symbolic-umask (cadr argv) current)))])
       (if mode
           (values (sh-ctx-with-runtime ctx (runtime-env-with-umask rt mode)) 0)
           (begin
             (write-err ctx (format "umask: invalid mode: ~a\n" (cadr argv)))
             (values ctx 2))))]
    [else
     (define arg (car argv))
     (define mode
       (or (parse-octal-umask arg)
           (with-handlers ([exn? (λ (_e) #f)])
             (parse-symbolic-umask arg current))))
     (cond
       [mode
        (values (sh-ctx-with-runtime ctx (runtime-env-with-umask rt mode)) 0)]
       [else
        (write-err ctx (format "umask: invalid mode: ~a\n" arg))
        (values ctx 2)])]))
