#lang racket

;;; rebuild/magicsh/syntax/pattern.rkt - shell glob patterns (case patterns, ${var#pat}, etc.)

(provide shell-pattern->regexp glob-match?)

(define (append-char-class! out pattern i n)
  ;; i points just after '['.  Returns next index after closing ']' or #f if
  ;; no closing bracket exists.
  (define negated?
    (and (< i n) (or (char=? (string-ref pattern i) #\!)
                     (char=? (string-ref pattern i) #\^))))
  (define start (if negated? (add1 i) i))
  (let loop ([k start])
    (cond
      [(>= k n) #f]
      [(and (char=? (string-ref pattern k) #\]) (> k start))
       (write-char #\[ out)
       (when negated? (write-char #\^ out))
       (write-string (substring pattern start k) out)
       (write-char #\] out)
       (add1 k)]
      [else (loop (add1 k))])))

(define (shell-pattern->regexp pattern)
  (define out (open-output-string))
  (define n (string-length pattern))
  (write-char #\^ out)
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
         (define next (append-char-class! out pattern (add1 i) n))
         (if next
             (loop next)
             (begin (write-string "\\[" out) (loop (add1 i))))]
        [else
         (write-string (regexp-quote (string ch)) out)
         (loop (add1 i))])))
  (write-char #\$ out)
  (pregexp (get-output-string out)))

(define (glob-match? pattern text)
  (regexp-match? (shell-pattern->regexp pattern) text))
