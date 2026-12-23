#lang racket

;;; magicsh/ui/render/prompt.rkt - prompt output normalization
;;;
;;; Prompt generators return a string, a prompt-segment, or a list of those.
;;; Plain strings may contain ANSI SGR sequences; prompt-segments carry
;;; semantic colors (including custom RGB) directly.  Everything is converted
;;; into a styled-line here; this module stays pure and never evaluates user
;;; prompt generators.

(require racket/string
         "../../prompt.rkt"
         "styled.rkt")

(provide
 prompt-output->styled-line
 ansi->styled-line)

;; ── style state shared by ANSI conversion ─────────────────────────────

(define color-names
  '#(black red green yellow blue magenta cyan white))

(define (index->color n)
  (cond
    [(and (exact-integer? n) (<= 0 n 7)) (vector-ref color-names n)]
    [(and (exact-integer? n) (<= 8 n 15))
     (string->symbol
      (string-append "bright-"
                     (symbol->string (vector-ref color-names (- n 8)))))]
    [else n]))

(struct pstate (fg bg attrs out) #:mutable)

(define (make-pstate) (pstate #f #f '() '()))

(define (attr-set? ps a) (and (memq a (pstate-attrs ps)) #t))

(define (add-attr! ps a)
  (unless (attr-set? ps a)
    (set-pstate-attrs! ps (cons a (pstate-attrs ps)))))

(define (remove-attr! ps a)
  (set-pstate-attrs! ps (remq a (pstate-attrs ps))))

(define (pstate-face ps)
  (define fg (pstate-fg ps))
  (define bg (pstate-bg ps))
  (define attrs (pstate-attrs ps))
  (and (or fg bg (pair? attrs))
       (face fg bg (reverse attrs))))

(define (pstate-emit! ps ch)
  (set-pstate-out! ps (cons (cons ch (pstate-face ps)) (pstate-out ps))))

(define (pstate-emit-string! ps s)
  (for ([ch (in-string s)]) (pstate-emit! ps ch)))

(define (parse-extended-color ps-list)
  ;; ps-list starts after the 38/48 parameter
  (cond
    [(and (pair? ps-list) (eqv? (car ps-list) 5) (pair? (cdr ps-list)))
     (values (index->color (or (cadr ps-list) 0)) (cddr ps-list))]
    [(and (pair? ps-list) (eqv? (car ps-list) 2) (>= (length ps-list) 4))
     (define r (or (cadr ps-list) 0))
     (define g (or (caddr ps-list) 0))
     (define b (or (cadddr ps-list) 0))
     (values (rgb r g b) (cddddr ps-list))]
    [else (values #f (if (pair? ps-list) (cdr ps-list) '()))]))

(define (pstate-apply-sgr! ps params)
  (let loop ([ps-list (if (null? params) (list 0) params)])
    (unless (null? ps-list)
      (define v (or (car ps-list) 0))
      (define rest (cdr ps-list))
      (cond
        [(= v 0)
         (set-pstate-fg! ps #f)
         (set-pstate-bg! ps #f)
         (set-pstate-attrs! ps '())
         (loop rest)]
        [(= v 1) (add-attr! ps 'bold) (loop rest)]
        [(= v 2) (add-attr! ps 'dim) (loop rest)]
        [(= v 3) (add-attr! ps 'italic) (loop rest)]
        [(= v 4) (add-attr! ps 'underline) (loop rest)]
        [(= v 7) (add-attr! ps 'reverse) (loop rest)]
        [(= v 22)
         (remove-attr! ps 'bold)
         (remove-attr! ps 'dim)
         (loop rest)]
        [(= v 23) (remove-attr! ps 'italic) (loop rest)]
        [(= v 24) (remove-attr! ps 'underline) (loop rest)]
        [(= v 27) (remove-attr! ps 'reverse) (loop rest)]
        [(= v 39) (set-pstate-fg! ps #f) (loop rest)]
        [(= v 49) (set-pstate-bg! ps #f) (loop rest)]
        [(and (>= v 30) (<= v 37))
         (set-pstate-fg! ps (index->color (- v 30)))
         (loop rest)]
        [(and (>= v 90) (<= v 97))
         (set-pstate-fg! ps (index->color (+ 8 (- v 90))))
         (loop rest)]
        [(and (>= v 40) (<= v 47))
         (set-pstate-bg! ps (index->color (- v 40)))
         (loop rest)]
        [(and (>= v 100) (<= v 107))
         (set-pstate-bg! ps (index->color (+ 8 (- v 100))))
         (loop rest)]
        [(= v 38)
         (define-values (color rest*)
           (parse-extended-color rest))
         (when color (set-pstate-fg! ps color))
         (loop rest*)]
        [(= v 48)
         (define-values (color rest*)
           (parse-extended-color rest))
         (when color (set-pstate-bg! ps color))
         (loop rest*)]
        [else (loop rest)]))))

(define (pstate->styled-line ps)
  (define cells (reverse (pstate-out ps)))
  (define text (list->string (map car cells)))
  (define faces-list (map cdr cells))
  (define faces
    (and (ormap values faces-list)
         (list->vector faces-list)))
  (styled-line text faces))

;; ── ANSI input ────────────────────────────────────────────────────────

(define (scan-csi s start)
  ;; start points just after "ESC [".  Returns (values params-list end-index)
  ;; where end-index is the index after the final byte.
  (define n (string-length s))
  (let loop ([j start] [params '()] [cur #f] [seen? #f])
    (cond
      [(>= j n) (values #f n)]
      [else
       (define ch (string-ref s j))
       (define code (char->integer ch))
       (cond
         [(<= 48 code 57)
          (loop (add1 j) params (+ (* (or cur 0) 10) (- code 48)) #t)]
         [(= code 59)
          (loop (add1 j)
                (append params (list (if seen? cur #f)))
                #f #f)]
         [(and (>= code 64) (<= code 126))
          (define ps (if seen? (append params (list cur)) params))
          (values (cons ch ps) (add1 j))]
         [else (loop (add1 j) params cur seen?)])])))

(define (skip-osc s start)
  (define n (string-length s))
  (let loop ([j start])
    (cond
      [(>= j n) n]
      [(char=? (string-ref s j) #\u0007) (add1 j)]
      [(and (char=? (string-ref s j) #\u001b)
            (< (add1 j) n)
            (char=? (string-ref s (add1 j)) #\\))
       (+ j 2)]
      [else (loop (add1 j))])))

(define (ansi->styled-line s)
  (unless (string? s) (error 'ansi->styled-line "expected string"))
  (define ps (make-pstate))
  (define n (string-length s))
  (let loop ([i 0])
    (when (< i n)
      (define ch (string-ref s i))
      (cond
        [(char=? ch #\u001b)
         (cond
           [(>= (add1 i) n) (loop n)]
           [else
            (define next (string-ref s (add1 i)))
            (cond
              [(char=? next #\[)
               (define-values (result end) (scan-csi s (+ i 2)))
               (cond
                 [(and result (char=? (car result) #\m))
                  (pstate-apply-sgr! ps (cdr result))
                  (loop end)]
                 [else (loop end)])]
              [(char=? next #\])
               (loop (skip-osc s (+ i 2)))]
              [else (loop (+ i 2))])])]
        [else
         (pstate-emit! ps ch)
         (loop (add1 i))])))
  (pstate->styled-line ps))

;; ── prompt output normalization ───────────────────────────────────────

(define (ensure-single-line who l)
  (define text (styled-line->string l))
  (when (regexp-match? #rx"[\r\n]" text)
    (error who "prompt must be a single line"))
  l)

(define (plain-string->styled-line s)
  (if (string-contains? s "\u001b")
      (ansi->styled-line s)
      (styled-line-from-string s #f)))

(define (styled-prompt-color c)
  (cond
    [(prompt-rgb? c) (rgb (prompt-rgb-r c) (prompt-rgb-g c) (prompt-rgb-b c))]
    [else c]))

(define (prompt-segment->styled-line seg)
  (define fg (styled-prompt-color (prompt-segment-fg seg)))
  (define bg (styled-prompt-color (prompt-segment-bg seg)))
  (define attrs (prompt-segment-attrs seg))
  (define face*
    (and (or fg bg (pair? attrs))
         (make-face #:fg fg #:bg bg #:attrs attrs)))
  (styled-line-from-string (prompt-segment-text seg) face*))

(define (prompt-output->styled-line out)
  (define l
    (cond
      [(string? out) (plain-string->styled-line out)]
      [(prompt-segment? out) (prompt-segment->styled-line out)]
      [(list? out)
       (for/fold ([acc (styled-line-empty)])
                 ([piece (in-list out)])
         (styled-line-append acc (prompt-output->styled-line piece)))]
      [else
       (error 'prompt-output->styled-line
              "prompt generator must return a string, prompt-segment, or list of outputs, got: ~s"
              out)]))
  (ensure-single-line 'prompt-output->styled-line l))
