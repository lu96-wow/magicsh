#lang racket

;;; rebuild/magicsh/posix/printf.rkt
;;;
;;; POSIX printf formatter: format reuse, width/precision, numeric bases,
;;; %b escape decoding, and \c early stop.

(require racket/string
         "common.rkt")

(provide builtin-printf)

;; ── printf ────────────────────────────────────────────────────────────

(define (hex-digit? ch)
  (or (char-numeric? ch)
      (memv (char-downcase ch) '(#\a #\b #\c #\d #\e #\f))))

(define (printf-escape s i)
  ;; i points at the char after the backslash.  Returns (values text next-i stop?)
  (define n (string-length s))
  (cond
    [(>= i n) (values "\\" i #f)]
    [else
     (define ch (string-ref s i))
     (case ch
       [(#\\) (values "\\" (add1 i) #f)]
       [(#\a) (values "\a" (add1 i) #f)]
       [(#\b) (values "\b" (add1 i) #f)]
       [(#\f) (values "\f" (add1 i) #f)]
       [(#\n) (values "\n" (add1 i) #f)]
       [(#\r) (values "\r" (add1 i) #f)]
       [(#\t) (values "\t" (add1 i) #f)]
       [(#\v) (values "\v" (add1 i) #f)]
       [(#\c) (values "" (add1 i) #t)]
       [(#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7)
        (define-values (digits next-i)
          (let loop ([j (if (char=? ch #\0) (add1 i) i)]
                     [k 0]
                     [acc '()])
            (if (and (< j n) (< k 3)
                     (char>=? (string-ref s j) #\0)
                     (char<=? (string-ref s j) #\7))
                (loop (add1 j) (add1 k) (cons (string-ref s j) acc))
                (values (reverse acc) j))))
        (if (null? digits)
            (values (string #\nul) next-i #f)
            (values (string (integer->char (string->number (list->string digits) 8)))
                    next-i #f))]
       [(#\x)
        (define-values (digits next-i)
          (let loop ([j (add1 i)] [k 0] [acc '()])
            (if (and (< j n) (< k 2)
                     (hex-digit? (string-ref s j)))
                (loop (add1 j) (add1 k) (cons (string-ref s j) acc))
                (values (reverse acc) j))))
        (if (null? digits)
            (values "x" next-i #f)
            (values (string (integer->char (string->number (list->string digits) 16)))
                    next-i #f))]
       [else (values (string ch) (add1 i) #f)])]))

(define (printf-decode-string s)
  ;; Returns (values decoded stop?)
  (define out (open-output-string))
  (let loop ([i 0])
    (cond
      [(>= i (string-length s)) (values (get-output-string out) #f)]
      [(char=? (string-ref s i) #\\)
       (define-values (txt next-i stop?) (printf-escape s (add1 i)))
       (write-string txt out)
       (if stop?
           (values (get-output-string out) #t)
           (loop next-i))]
      [else
       (write-char (string-ref s i) out)
       (loop (add1 i))])))

(define (printf-pad s width left? zero?)
  (define len (string-length s))
  (cond
    [(or (not width) (<= width len)) s]
    [else
     (define pad (- width len))
     (cond
       [left? (string-append s (make-string pad #\space))]
       [zero?
        ;; Keep sign / base prefix before zero padding (e.g. %05d of -42).
        (define sign-len
          (if (and (>= len 1)
                   (memv (string-ref s 0) '(#\- #\+ #\space)))
              1 0))
        (define base-len
          (if (and (>= (- len sign-len) 2)
                   (let ([rest (substring s sign-len)])
                     (or (string-prefix? rest "0x")
                         (string-prefix? rest "0X"))))
              2 0))
        (define prefix-len (+ sign-len base-len))
        (string-append (substring s 0 prefix-len)
                       (make-string pad #\0)
                       (substring s prefix-len))]
       [else (string-append (make-string pad #\space) s)])]))

(define (printf-integer s)
  (define t (string-trim s))
  (define n
    (cond
      [(string=? t "") 0]
      [else (or (string->number t) 0)]))
  (inexact->exact (truncate n)))

(define (printf-real s)
  (define t (string-trim s))
  (or (and (not (string=? t "")) (string->number t)) 0.0))

(define (builtin-printf argv ctx)
  (cond
    [(null? argv)
     (write-err ctx "printf: format argument required\n")
     (values ctx 2)]
    [else
     (define fmt (car argv))
     (define initial-args (cdr argv))
     (define out (open-output-string))
     (define (emit s) (write-string s out))
     (define (run-pass args)
       ;; Returns (values remaining-args saw-conversion? stopped?).  `stopped?`
       ;; is true after a \c escape in the format or a %b argument.
       (let loop ([i 0] [args args] [saw-conv? #f])
         (cond
           [(>= i (string-length fmt))
            (values args saw-conv? #f)]
           [(char=? (string-ref fmt i) #\\)
            (define-values (txt next-i stop-esc?) (printf-escape fmt (add1 i)))
            (emit txt)
            (if stop-esc?
                (values args saw-conv? #t)
                (loop next-i args saw-conv?))]
           [(char=? (string-ref fmt i) #\%)
            (define-values (spec next-i end?)
              (let scan ([j (add1 i)] [flags '()] [width #f] [prec #f])
                (cond
                  [(>= j (string-length fmt))
                   (values (list flags width prec #\%) j #f)]
                  [(memv (string-ref fmt j) '(#\- #\+ #\space #\# #\0))
                   (scan (add1 j)
                         (cons (string-ref fmt j) flags)
                         width prec)]
                  [(char-numeric? (string-ref fmt j))
                   (let loop2 ([k j] [acc '()])
                     (if (and (< k (string-length fmt))
                              (char-numeric? (string-ref fmt k)))
                         (loop2 (add1 k) (cons (string-ref fmt k) acc))
                         (scan k flags
                               (string->number (list->string (reverse acc)))
                               prec)))]
                  [(char=? (string-ref fmt j) #\.)
                   (let loop2 ([k (add1 j)] [acc '()])
                     (if (and (< k (string-length fmt))
                              (char-numeric? (string-ref fmt k)))
                         (loop2 (add1 k) (cons (string-ref fmt k) acc))
                         (scan k flags width
                               (string->number
                                (let ([d (list->string (reverse acc))])
                                  (if (string=? d "") "0" d))))))]
                  [(or (char-alphabetic? (string-ref fmt j))
                       (char=? (string-ref fmt j) #\%))
                   (values (list flags width prec (string-ref fmt j))
                           (add1 j) #f)]
                  [else
                   (values (list flags width prec #\%) (add1 j) #f)])))
            (cond
              [end?
               (emit "%")
               (loop next-i args saw-conv?)]
              [else
               (define flags (car spec))
               (define width (cadr spec))
               (define prec (caddr spec))
               (define conv (cadddr spec))
               (define left? (and (memv #\- flags) #t))
               (define zero? (and (memv #\0 flags) (not left?)))
               (define (next-arg)
                 (cond
                   [(pair? args) (values (car args) (cdr args))]
                   [else (values "" args)]))
               (cond
                 [(char=? conv #\%)
                  (emit "%")
                  (loop next-i args saw-conv?)]
                 [(char=? conv #\s)
                  (define-values (arg args*) (next-arg))
                  (define s (if (and prec (< prec (string-length arg)))
                                (substring arg 0 prec)
                                arg))
                  (emit (printf-pad s width left? #f))
                  (loop next-i args* #t)]
                 [(char=? conv #\b)
                  (define-values (arg args*) (next-arg))
                  (define-values (s stop-b?) (printf-decode-string arg))
                  (emit (printf-pad s width left? #f))
                  (if stop-b?
                      (values args* #t #t)
                      (loop next-i args* #t))]
                 [(char=? conv #\c)
                  (define-values (arg args*) (next-arg))
                  (define s (if (string=? arg "") "" (substring arg 0 1)))
                  (emit (printf-pad s width left? #f))
                  (loop next-i args* #t)]
                 [(memv conv '(#\d #\i #\u #\o #\x #\X))
                  (define-values (arg args*) (next-arg))
                  (define n (printf-integer arg))
                  (define absn (abs n))
                  (define digits
                    (case conv
                      [(#\o) (number->string absn 8)]
                      [(#\x) (number->string absn 16)]
                      [(#\X) (string-upcase (number->string absn 16))]
                      [else (number->string absn)]))
                  (define body
                    (case conv
                      [(#\o) (string-append (if (and (memv #\# flags)
                                                      (not (string-prefix? digits "0")))
                                                 "0" "")
                                            digits)]
                      [(#\x) (string-append (if (and (memv #\# flags)
                                                      (not (string=? digits "0")))
                                                 "0x" "")
                                            digits)]
                      [(#\X) (string-append (if (and (memv #\# flags)
                                                      (not (string=? digits "0")))
                                                 "0X" "")
                                            digits)]
                      [else digits]))
                  (define signed
                    (if (and (< n 0) (memv conv '(#\d #\i)))
                        (string-append "-" body)
                        (if (and (memv #\+ flags) (memv conv '(#\d #\i)))
                            (string-append "+" body)
                            body)))
                  (emit (printf-pad signed width left? zero?))
                  (loop next-i args* #t)]
                 [(memv conv '(#\f #\F #\e #\E #\g #\G))
                  (define-values (arg args*) (next-arg))
                  (define v (printf-real arg))
                  (define s
                    (cond
                      [(and prec (memv conv '(#\f #\F)))
                       (real->decimal-string (exact->inexact v) prec)]
                      [else (number->string v)]))
                  (emit (printf-pad s width left? zero?))
                  (loop next-i args* #t)]
                 [else
                  (emit (string conv))
                  (loop next-i args #t)])])]
           [else
            (emit (string (string-ref fmt i)))
            (loop (add1 i) args saw-conv?)])))
     (let loop ([args initial-args])
       (define-values (remaining saw-conv? stopped?)
         (run-pass args))
       (when (and (not stopped?) (pair? remaining) saw-conv?)
         (loop remaining)))
     (write-out ctx (get-output-string out))
     (values ctx 0)]))

