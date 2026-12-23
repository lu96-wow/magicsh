#lang racket

;;; rebuild/magicsh/posix/pattern.rkt - POSIX shell glob patterns (case patterns, ${var#pat}, etc.)
;;;
;;; Converts POSIX shell pattern syntax to a full-string regexp:
;;;   * ? [...] with ranges, negation (! or ^), literal `]` first,
;;;   POSIX character classes [:alpha:] etc., and backslash escapes.

(provide shell-pattern->regexp glob-match?)

(define posix-char-classes
  '("alnum" "alpha" "blank" "cntrl" "digit" "graph"
    "lower" "print" "punct" "space" "upper" "xdigit"))

(define (char-token? tok)
  (and (pair? tok) (memq (car tok) '(char escaped))))

(define (unescaped-hyphen? tok)
  (and (char-token? tok)
       (eq? (car tok) 'char)
       (char=? (cadr tok) #\-)))

(define (escape-class-char ch)
  (if (memv ch '(#\\ #\] #\^ #\- #\[))
      (string #\\ ch)
      (string ch)))

(define (build-bracket-regex tokens negated?)
  (define out (open-output-string))
  (write-char #\[ out)
  (when negated? (write-char #\^ out))
  (let loop ([ts tokens])
    (cond
      [(null? ts) (void)]
      [(and (pair? (cdr ts))
            (pair? (cddr ts))
            (char-token? (car ts))
            (unescaped-hyphen? (cadr ts))
            (char-token? (caddr ts)))
       (define lo (cadr (car ts)))
       (define hi (cadr (caddr ts)))
       (cond
         [(char<=? lo hi)
          (write-string (escape-class-char lo) out)
          (write-char #\- out)
          (write-string (escape-class-char hi) out)]
         [else
          ;; Descending ranges are treated as literal characters in POSIX
          ;; shells; keep the hyphen literal instead of producing an invalid
          ;; regexp character range.
          (write-string (escape-class-char lo) out)
          (write-string "\\-" out)
          (write-string (escape-class-char hi) out)])
       (loop (cdddr ts))]
      [else
       (define tok (car ts))
       (cond
         [(eq? (car tok) 'class)
          (write-string "[:" out)
          (write-string (cadr tok) out)
          (write-string ":]" out)]
         [(eq? (car tok) 'escaped)
          (write-string (escape-class-char (cadr tok)) out)]
         [(char=? (cadr tok) #\-)
          (write-string "\\-" out)]
         [else
          (write-string (escape-class-char (cadr tok)) out)])
       (loop (cdr ts))]))
  (write-char #\] out)
  (get-output-string out))

;; Parse a bracket expression starting just after `[`.  Returns
;; (cons regexp-fragment next-index) or #f when no closing `]` exists, in
;; which case the caller treats `[` as a literal character.
(define (parse-bracket pattern start n)
  (define negated?
    (and (< start n)
         (memv (string-ref pattern start) '(#\! #\^))))
  (define i (if negated? (add1 start) start))
  (let loop ([k i] [first? #t] [tokens '()])
    (cond
      [(>= k n) #f]
      [else
       (define ch (string-ref pattern k))
       (cond
         [(and (char=? ch #\]) (not first?))
          (cons (build-bracket-regex (reverse tokens) negated?)
                (add1 k))]
         [(char=? ch #\\)
          (if (< (add1 k) n)
              (loop (+ k 2) #f
                    (cons (list 'escaped (string-ref pattern (add1 k))) tokens))
              (loop (add1 k) #f
                    (cons (list 'char ch) tokens)))]
         [(and (char=? ch #\[)
               (< (add1 k) n)
               (memv (string-ref pattern (add1 k)) '(#\: #\. #\=)))
          (define marker (string-ref pattern (add1 k)))
          (define closer (string marker #\]))
          (define close-idx
            (let search ([j (+ k 2)])
              (cond
                [(> (+ j 2) n) #f]
                [(string=? (substring pattern j (+ j 2)) closer) j]
                [else (search (add1 j))])))
          (cond
            [close-idx
             (define content (substring pattern (+ k 2) close-idx))
             (define next (+ close-idx 2))
             (cond
               [(char=? marker #\:)
                (if (member content posix-char-classes)
                    (loop next #f
                          (cons (list 'class content) tokens))
                    ;; Unknown POSIX class name: treat `[` literally and let
                    ;; the remaining characters be parsed normally.
                    (loop (add1 k) #f
                          (cons (list 'char ch) tokens)))]
               [else
                ;; Collating/equivalence elements [.x.] / [=x=]: treat the
                ;; element's characters as literal class members.
                (define toks
                  (for/fold ([ts tokens]) ([c (in-string content)])
                    (cons (list 'escaped c) ts)))
                (loop next #f toks)])]
            [else
             (loop (add1 k) #f
                   (cons (list 'char ch) tokens))])]
         [else
          (loop (add1 k) #f
                (cons (list 'char ch) tokens))])])))

(define (shell-pattern->regexp pattern)
  (define out (open-output-string))
  (define n (string-length pattern))
  (write-string "(?s:^" out)
  (let loop ([i 0])
    (when (< i n)
      (define ch (string-ref pattern i))
      (cond
        [(char=? ch #\*) (write-string ".*" out) (loop (add1 i))]
        [(char=? ch #\?) (write-char #\. out) (loop (add1 i))]
        [(char=? ch #\\)
         (if (< (add1 i) n)
             (begin
               (write-string (regexp-quote
                              (string (string-ref pattern (add1 i)))) out)
               (loop (+ i 2)))
             (begin (write-string "\\\\" out) (loop (add1 i))))]
        [(char=? ch #\[)
         (define parsed (parse-bracket pattern (add1 i) n))
         (if parsed
             (begin
               (write-string (car parsed) out)
               (loop (cdr parsed)))
             (begin (write-string "\\[" out) (loop (add1 i))))]
        [else
         (write-string (regexp-quote (string ch)) out)
         (loop (add1 i))])))
  (write-string "$)" out)
  (pregexp (get-output-string out)))

(define (glob-match? pattern text)
  (regexp-match? (shell-pattern->regexp pattern) text))
