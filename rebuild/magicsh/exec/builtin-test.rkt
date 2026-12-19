#lang racket

;;; rebuild/magicsh/exec/builtin-test.rkt
;;;
;;; POSIX test / [ expression evaluator.  This is a small predicate language
;;; over strings/paths/integers, independent of the shell builtin registry and
;;; of job control.

(require racket/list
         racket/file
         racket/path
         "../env/runtime.rkt"
         "context.rkt"
         "io.rkt")

(provide builtin-test builtin-bracket)

(define (write-err ctx v)
  (io-write-err (sh-ctx-io ctx) v))

;; ── test / [ ──────────────────────────────────────────────────────────

(define test-unary-ops
  '("-z" "-n" "-e" "-f" "-d" "-r" "-w" "-x" "-s" "-L" "-h"
    "-b" "-c" "-p" "-S" "-t"))

(define test-binary-ops
  '("=" "==" "!=" "<" ">" "-eq" "-ne" "-lt" "-le" "-gt" "-ge"
    "-ef" "-nt" "-ot"))

(define (test-eval argv cwd)
  (define (test-path p) (path->complete-path p cwd))
  (define (test-exists? p)
    (define path (test-path p))
    (or (file-exists? path) (directory-exists? path)))
  (define (test-permission? p perm)
    (with-handlers ([exn? (λ (e) #f)])
      (and (test-exists? p)
           (member perm (file-or-directory-permissions (test-path p)))
           #t)))
  (define (parse-integer s)
    (define v (string->number s))
    (if (exact-integer? v)
        v
        (error 'test "integer expression expected: ~a" s)))
  (define (eval-unary op arg)
    (cond
      [(string=? op "-z") (string=? arg "")]
      [(string=? op "-n") (not (string=? arg ""))]
      [(string=? op "-e") (test-exists? arg)]
      [(string=? op "-f") (file-exists? (test-path arg))]
      [(string=? op "-d") (directory-exists? (test-path arg))]
      [(or (string=? op "-L") (string=? op "-h"))
       (with-handlers ([exn? (λ (e) #f)])
         (link-exists? (test-path arg)))]
      [(string=? op "-s")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-size (test-path arg)) 0))]
      [(string=? op "-r") (test-permission? arg 'read)]
      [(string=? op "-w") (test-permission? arg 'write)]
      [(string=? op "-x") (test-permission? arg 'execute)]
      [(string=? op "-t") #f]
      [else #f]))
  (define (eval-binary a op b)
    (cond
      [(or (string=? op "=") (string=? op "==")) (string=? a b)]
      [(string=? op "!=") (not (string=? a b))]
      [(string=? op "<") (string<? a b)]
      [(string=? op ">") (string>? a b)]
      [(string=? op "-eq") (= (parse-integer a) (parse-integer b))]
      [(string=? op "-ne") (not (= (parse-integer a) (parse-integer b)))]
      [(string=? op "-lt") (< (parse-integer a) (parse-integer b))]
      [(string=? op "-le") (<= (parse-integer a) (parse-integer b))]
      [(string=? op "-gt") (> (parse-integer a) (parse-integer b))]
      [(string=? op "-ge") (>= (parse-integer a) (parse-integer b))]
      [(string=? op "-ef")
       (and (test-exists? a) (test-exists? b)
            (equal? (simplify-path (test-path a))
                    (simplify-path (test-path b))))]
      [(string=? op "-nt")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-or-directory-modify-seconds (test-path a))
            (file-or-directory-modify-seconds (test-path b))))]
      [(string=? op "-ot")
       (with-handlers ([exn? (λ (e) #f)])
         (< (file-or-directory-modify-seconds (test-path a))
            (file-or-directory-modify-seconds (test-path b))))]
      [else (error 'test "unknown binary operator: ~a" op)]))
  (define (parse-primary args)
    (cond
      [(null? args) (values #f '())]
      [(string=? (car args) "(")
       (define-values (v rest) (parse-or (cdr args)))
       (cond
         [(and (pair? rest) (string=? (car rest) ")"))
          (values v (cdr rest))]
         [else (error 'test "expected )")])]
      [else
       (define a (car args))
       (define rest (cdr args))
       (cond
         [(and (member a test-unary-ops) (pair? rest))
          (values (eval-unary a (car rest)) (cdr rest))]
         [(and (pair? rest)
               (member (car rest) test-binary-ops)
               (pair? (cdr rest)))
          (values (eval-binary a (car rest) (cadr rest)) (cddr rest))]
         [else (values (not (string=? a "")) rest)])]))
  (define (parse-not args)
    (cond
      [(and (pair? args) (string=? (car args) "!"))
       (define-values (v rest) (parse-not (cdr args)))
       (values (not v) rest)]
      [else (parse-primary args)]))
  (define (parse-and args)
    (define-values (v rest) (parse-not args))
    (let loop ([v v] [rest rest])
      (if (and (pair? rest) (string=? (car rest) "-a"))
          (let-values ([(rhs rest*) (parse-not (cdr rest))])
            (loop (and v rhs) rest*))
          (values v rest))))
  (define (parse-or args)
    (define-values (v rest) (parse-and args))
    (let loop ([v v] [rest rest])
      (if (and (pair? rest) (string=? (car rest) "-o"))
          (let-values ([(rhs rest*) (parse-and (cdr rest))])
            (loop (or v rhs) rest*))
          (values v rest))))
  (define-values (result rest) (parse-or argv))
  (unless (null? rest)
    (error 'test "too many arguments"))
  result)

(define (builtin-test argv ctx)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (with-handlers
      ([exn:fail? (λ (e)
                    (write-err ctx (format "~a\n" (exn-message e)))
                    (values ctx 2))])
    (define result (test-eval argv cwd))
    (values ctx (if result 0 1))))

(define (builtin-bracket argv ctx)
  (cond
    [(and (pair? argv) (string=? (last argv) "]"))
     (builtin-test (drop-right argv 1) ctx)]
    [else
     (write-err ctx "[: missing ]\n")
     (values ctx 2)]))

