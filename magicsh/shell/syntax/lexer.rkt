#lang racket

;;; magicsh - shell lexer: words, quoting, variables, operators, redirections

(require racket/list
         racket/string
         "ast.rkt")

(provide lex-source)

;; ── lexer ─────────────────────────────────────────────────────────────

(define (space-char? ch)
  (and ch (or (char=? ch #\space) (char=? ch #\tab) (char=? ch #\return))))

(define (word-delimiter? ch)
  (and ch
       (or (space-char? ch)
           (char=? ch #\newline)
           (memv ch '(#\| #\& #\; #\< #\>)))))

(define (parse-var-at s i n)
  ;; returns (cons name next-i) or #f
  (if (>= i n)
      #f
      (let ([ch (string-ref s i)])
        (cond
          [(char=? ch #\{)
           (let loop ([j (add1 i)])
             (cond
               [(>= j n) (incomplete! "unterminated ${...}")]
               [(char=? (string-ref s j) #\})
                (cons (substring s (add1 i) j) (add1 j))]
               [else (loop (add1 j))]))]
          [(char=? ch #\?) (cons "?" (add1 i))]
          [(or (char-alphabetic? ch) (char=? ch #\_))
           (let loop ([j (add1 i)])
             (if (and (< j n)
                      (let ([c (string-ref s j)])
                        (or (char-alphabetic? c)
                            (char-numeric? c)
                            (char=? c #\_))))
                 (loop (add1 j))
                 (cons (substring s i j) j)))]
          [else #f]))))

(define (op-at s i n)
  (define ch (string-ref s i))
  (cond
    [(char=? ch #\|)
     (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\|))
         "||" "|")]
    [(char=? ch #\&)
     (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\&))
         "&&" "&")]
    [(char=? ch #\;) ";"]
    [(char=? ch #\<) "<"]
    [(char=? ch #\>) (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\>)) ">>" ">")]
    [(char-numeric? ch)
     (define tail (substring s i))
     (define m (regexp-match #px"^[0-9]+(>&[0-9]+|>>|>)" tail))
     (and m (car m))]
    [else #f]))

(define (lex-source s)
  (define n (string-length s))
  (define i 0)
  (define tokens '())
  (define (push! k v) (set! tokens (cons (token k v) tokens)))
  (define (read-word!)
    (define rev-pieces '())
    (define started? #f)
    (define (emit-lit! txt quoted?)
      (when (or quoted? (> (string-length txt) 0))
        (set! started? #t)
        (set! rev-pieces (cons (lit txt quoted?) rev-pieces))))
    (define (emit-var! name split?)
      (set! started? #t)
      (set! rev-pieces (cons (var name split?) rev-pieces)))
    (let loop ()
      (when (< i n)
        (define ch (string-ref s i))
        (cond
          [(word-delimiter? ch) (void)]
          [(char=? ch #\')
           (set! started? #t)
           (set! i (add1 i))
           (let scan ([j i])
             (cond
               [(>= j n) (incomplete! "unterminated single quote")]
               [(char=? (string-ref s j) #\')
                (emit-lit! (substring s i j) #t)
                (set! i (add1 j))
                (loop)]
               [else (scan (add1 j))]))]
          [(char=? ch #\")
           (set! started? #t)
           (emit-lit! "" #t)
           (set! i (add1 i))
           (let scan ()
             (cond
               [(>= i n) (incomplete! "unterminated double quote")]
               [(char=? (string-ref s i) #\")
                (set! i (add1 i))
                (loop)]
               [(char=? (string-ref s i) #\\)
                (when (>= (add1 i) n) (incomplete! "trailing backslash"))
                (define nx (string-ref s (add1 i)))
                (if (char=? nx #\newline)
                    (set! i (+ i 2))
                    (begin (emit-lit! (string nx) #t) (set! i (+ i 2))))
                (scan)]
               [(char=? (string-ref s i) #\$)
                (define pv (parse-var-at s (add1 i) n))
                (if pv
                    (begin (emit-var! (car pv) #f)
                           (set! i (cdr pv)))
                    (begin (emit-lit! "$" #t) (set! i (add1 i))))
                (scan)]
               [else
                (emit-lit! (string (string-ref s i)) #t)
                (set! i (add1 i))
                (scan)]))]
          [(char=? ch #\\)
           (set! started? #t)
           (when (>= (add1 i) n) (incomplete! "trailing backslash"))
           (define nx (string-ref s (add1 i)))
           (if (char=? nx #\newline)
               (set! i (+ i 2))
               (begin (emit-lit! (string nx) #t) (set! i (+ i 2))))
           (loop)]
          [(char=? ch #\$)
           (define pv (parse-var-at s (add1 i) n))
           (if pv
               (begin (emit-var! (car pv) #t)
                      (set! i (cdr pv)))
               (begin (emit-lit! "$" #f) (set! i (add1 i))))
           (loop)]
          [else
           (emit-lit! (string ch) #f)
           (set! i (add1 i))
           (loop)])))
    (when started?
      (push! 'word (word-token (reverse rev-pieces)))))
  (let loop ()
    (when (< i n)
      (define ch (string-ref s i))
      (cond
        [(space-char? ch) (set! i (add1 i)) (loop)]
        [(char=? ch #\newline)
         (push! 'newline #f)
         (set! i (add1 i))
         (loop)]
        [(char=? ch #\#)
         ;; comment to end of line
         (let skip ()
           (when (and (< i n) (not (char=? (string-ref s i) #\newline)))
             (set! i (add1 i))
             (skip)))
         (loop)]
        [else
         (define op (op-at s i n))
         (if op
             (begin
               (push! 'op op)
               (set! i (+ i (string-length op)))
               (loop))
             (begin
               (read-word!)
               (loop)))])))
  (push! 'eof #f)
  (reverse tokens))

