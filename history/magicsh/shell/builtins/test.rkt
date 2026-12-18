#lang racket

;;; magicsh - test builtin conditional expression evaluator

(require racket/list
         racket/string
         racket/file
         racket/path
         "../io.rkt"
         "../state.rkt")

(provide builtin-test)

(define test-unary-ops
  '("-z" "-n" "-e" "-f" "-d" "-r" "-w" "-x" "-s" "-L" "-h"
    "-b" "-c" "-p" "-S" "-t"))

(define test-binary-ops
  '("=" "==" "!=" "<" ">" "-eq" "-ne" "-lt" "-le" "-gt" "-ge"
    "-ef" "-nt" "-ot"))

(define (test-path st p)
  (path->complete-path p (shell-state-cwd st)))

(define (test-exists? st p)
  (define path (test-path st p))
  (or (file-exists? path) (directory-exists? path)))

(define (test-permission? st p perm)
  (with-handlers ([exn? (λ (e) #f)])
    (and (test-exists? st p)
         (member perm (file-or-directory-permissions (test-path st p)))
         #t)))

(define (test-eval args st)
  (define (parse-integer s)
    (define v (string->number s))
    (if (exact-integer? v) v (error 'test "integer expression expected: ~a" s)))
  (define (eval-unary op arg)
    (cond
      [(string=? op "-z") (string=? arg "")]
      [(string=? op "-n") (not (string=? arg ""))]
      [(string=? op "-e") (test-exists? st arg)]
      [(string=? op "-f") (file-exists? (test-path st arg))]
      [(string=? op "-d") (directory-exists? (test-path st arg))]
      [(or (string=? op "-L") (string=? op "-h"))
       (with-handlers ([exn? (λ (e) #f)])
         (link-exists? (test-path st arg)))]
      [(string=? op "-s")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-size (test-path st arg)) 0))]
      [(string=? op "-r") (test-permission? st arg 'read)]
      [(string=? op "-w") (test-permission? st arg 'write)]
      [(string=? op "-x") (test-permission? st arg 'execute)]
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
       (and (test-exists? st a) (test-exists? st b)
            (equal? (simplify-path (test-path st a))
                    (simplify-path (test-path st b))))]
      [(string=? op "-nt")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-or-directory-modify-seconds (test-path st a))
            (file-or-directory-modify-seconds (test-path st b))))]
      [(string=? op "-ot")
       (with-handlers ([exn? (λ (e) #f)])
         (< (file-or-directory-modify-seconds (test-path st a))
            (file-or-directory-modify-seconds (test-path st b))))]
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
         [else
          (values (not (string=? a "")) rest)])]))
  (define (parse-not args)
    (cond
      [(and (pair? args) (string=? (car args) "!") (pair? (cdr args)))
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
  (define-values (result rest) (parse-or args))
  (unless (null? rest)
    (error 'test "too many arguments"))
  result)

(define (builtin-test args st io)
  (with-handlers
      ([exn:fail? (λ (e)
                    (io-write-err io (format "~a\n" (exn-message e)))
                    (values st 2))])
    (define result (test-eval args st))
    (values st (if result 0 1))))

