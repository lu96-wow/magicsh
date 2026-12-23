#lang racket

;;; rebuild/magicsh/syntax/arithmetic.rkt
;;;
;;; Shell-style integer arithmetic parser/evaluator for $((...)), $[...],
;;; ((...)) and for ((...)).  Supports the common C-like operator set,
;;; variable reads/assignments, ++/--, ternary and comma.  Calls back into
;;; an immutable environment via `lookup`; assignments are returned to the
;;; caller instead of mutating global state.

(require racket/list
         racket/string)

(provide eval-arith
         arith-literal->number)

;; ── number literals ───────────────────────────────────────────────────

(define (digit-value ch)
  (cond
    [(and (char>=? ch #\0) (char<=? ch #\9)) (- (char->integer ch) (char->integer #\0))]
    [(and (char>=? ch #\a) (char<=? ch #\z)) (+ 10 (- (char->integer ch) (char->integer #\a)))]
    [(and (char>=? ch #\A) (char<=? ch #\Z)) (+ 36 (- (char->integer ch) (char->integer #\A)))]
    [(char=? ch #\@) 62]
    [(char=? ch #\_) 63]
    [else #f]))

(define (parse-base-digits digits base)
  (let loop ([cs (string->list digits)] [acc 0])
    (cond
      [(null? cs) acc]
      [else
       (define d (digit-value (car cs)))
       (cond
         [(not d) #f]
         [(>= d base) #f]
         [else (loop (cdr cs) (+ (* acc base) d))])])))

(define (arith-literal->number s)
  (define t (string-trim s))
  (cond
    [(string=? t "") #f]
    [(regexp-match #px"^([+-]?)0[xX]([0-9a-fA-F]+)$" t)
     => (λ (m)
          (define n (string->number (caddr m) 16))
          (and n (if (string=? (cadr m) "-") (- n) n)))]
    [(regexp-match #px"^([+-]?)0([0-7]+)$" t)
     => (λ (m)
          (define n (string->number (caddr m) 8))
          (and n (if (string=? (cadr m) "-") (- n) n)))]
    [(regexp-match #px"^([+-]?)([0-9]+)#([0-9A-Za-z@_]+)$" t)
     => (λ (m)
          (define base (string->number (caddr m)))
          (define n (and base (>= base 2) (<= base 64)
                         (parse-base-digits (cadddr m) base)))
          (and n (if (string=? (cadr m) "-") (- n) n)))]
    [(regexp-match #px"^([+-]?)([0-9]+)$" t)
     => (λ (m)
          (define n (string->number (caddr m)))
          (and n (if (string=? (cadr m) "-") (- n) n)))]
    [else #f]))

;; ── tokenizer ─────────────────────────────────────────────────────────

(define arith-ops
  '("<<=" ">>=" "++" "--" "**" "&&" "||" "==" "!=" "<=" ">=" "<<" ">>"
    "+=" "-=" "*=" "/=" "%=" "&=" "^=" "|="
    "=" "+" "-" "*" "/" "%" "<" ">" "!" "~" "&" "^" "|" "?" ":" "," "(" ")"))

(define (tokenize source)
  (define n (string-length source))
  (let loop ([i 0] [acc '()])
    (cond
      [(>= i n) (reverse acc)]
      [else
       (define ch (string-ref source i))
       (cond
         [(char-whitespace? ch) (loop (add1 i) acc)]
         [(char-numeric? ch)
          (let scan ([j (add1 i)])
            (if (and (< j n)
                     (let ([c (string-ref source j)])
                       (or (or (char-alphabetic? c) (char-numeric? c))
                           (memv c '(#\# #\@ #\_)))))
                (scan (add1 j))
                (loop j (cons (list 'num (substring source i j)) acc))))]
         [(or (char-alphabetic? ch) (char=? ch #\_))
          (let scan ([j (add1 i)])
            (if (and (< j n)
                     (let ([c (string-ref source j)])
                       (or (char-alphabetic? c)
                           (char-numeric? c)
                           (char=? c #\_))))
                (scan (add1 j))
                (loop j (cons (list 'id (substring source i j)) acc))))]
         [(char=? ch #\$)
          (cond
            [(>= (add1 i) n)
             (error 'magicsh "invalid arithmetic expression: ~a" source)]
            [(char=? (string-ref source (add1 i)) #\{)
             (define close
               (let find ([j (+ i 2)])
                 (cond
                   [(>= j n) #f]
                   [(char=? (string-ref source j) #\}) j]
                   [else (find (add1 j))])))
             (unless close
               (error 'magicsh "unterminated ${...} in arithmetic expression"))
             (loop (add1 close)
                   (cons (list 'id (substring source (+ i 2) close)) acc))]
            [else
             (define start (add1 i))
             (define end
               (let scan ([j start])
                 (if (and (< j n)
                          (let ([c (string-ref source j)])
                            (or (char-alphabetic? c)
                                (char-numeric? c)
                                (char=? c #\_))))
                     (scan (add1 j))
                     j)))
             (when (= end start)
               (error 'magicsh "invalid arithmetic expression: ~a" source))
             (loop end (cons (list 'id (substring source start end)) acc))])]
         [else
          (define op
            (for/first ([candidate (in-list arith-ops)]
                        #:when (and (<= (+ i (string-length candidate)) n)
                                    (string=? candidate
                                              (substring source i
                                                         (+ i (string-length candidate))))))
              candidate))
          (unless op
            (error 'magicsh "unexpected character in arithmetic expression: ~a" ch))
          (loop (+ i (string-length op))
                (cons (list 'op op) acc))])])))

;; ── parser ────────────────────────────────────────────────────────────

(define assignment-ops
  '("=" "+=" "-=" "*=" "/=" "%=" "<<=" ">>=" "&=" "^=" "|="))

(define (op-precedence op)
  (cond
    [(member op assignment-ops) 2]
    [(string=? op "?") 3]
    [(string=? op "||") 4]
    [(string=? op "&&") 5]
    [(string=? op "|") 6]
    [(string=? op "^") 7]
    [(string=? op "&") 8]
    [(or (string=? op "==") (string=? op "!=")) 9]
    [(member op '("<" "<=" ">" ">=")) 10]
    [(member op '("<<" ">>")) 11]
    [(member op '("+" "-")) 12]
    [(member op '("*" "/" "%")) 13]
    [(string=? op "**") 14]
    [else #f]))

(define (parse-arith-tokens tokens source)
  (define pos (box 0))
  (define (peek) (and (< (unbox pos) (length tokens))
                      (list-ref tokens (unbox pos))))
  (define (next!) (define t (peek)) (set-box! pos (add1 (unbox pos))) t)
  (define (op-token? t op)
    (and t (eq? (car t) 'op) (string=? (cadr t) op)))
  (define (expect-op op)
    (unless (op-token? (peek) op)
      (error 'magicsh "arithmetic expression: expected ~a in ~a" op source))
    (next!))
  (define (var-name-of node)
    (unless (and (pair? node) (eq? (car node) 'var))
      (error 'magicsh "arithmetic assignment target must be a variable in ~a" source))
    (cadr node))

  (define (parse-primary)
    (define t (next!))
    (cond
      [(not t) (error 'magicsh "unexpected end of arithmetic expression: ~a" source)]
      [(eq? (car t) 'num)
       (define n (arith-literal->number (cadr t)))
       (unless n (error 'magicsh "invalid integer in arithmetic expression: ~a" (cadr t)))
       (list 'num n)]
      [(eq? (car t) 'id) (list 'var (cadr t))]
      [(op-token? t "(")
       (define e (parse-expr 0))
       (expect-op ")")
       e]
      [else (error 'magicsh "unexpected token in arithmetic expression: ~a" source)]))

  (define (parse-unary)
    (define t (peek))
    (cond
      [(op-token? t "++")
       (next!)
       (define v (parse-primary))
       (list 'pre "++" (var-name-of v))]
      [(op-token? t "--")
       (next!)
       (define v (parse-primary))
       (list 'pre "--" (var-name-of v))]
      [(or (op-token? t "+") (op-token? t "-")
           (op-token? t "!") (op-token? t "~"))
       (define op (cadr (next!)))
       (list 'un op (parse-unary))]
      [else
       (define node (parse-primary))
       (let loop ([node node])
         (define p (peek))
         (cond
           [(op-token? p "++")
            (next!)
            (loop (list 'post "++" (var-name-of node)))]
           [(op-token? p "--")
            (next!)
            (loop (list 'post "--" (var-name-of node)))]
           [else node]))]))

  (define (parse-expr min-prec)
    (let loop ([lhs (parse-unary)])
      (define t (peek))
      (cond
        [(not (and t (eq? (car t) 'op))) lhs]
        [else
         (define op (cadr t))
         (cond
           [(member op assignment-ops)
            (if (< 2 min-prec)
                lhs
                (begin
                  (next!)
                  (let ([rhs (parse-expr 2)])
                    (loop (list 'assign op (var-name-of lhs) rhs)))))]
           [(string=? op "?")
            (if (< 3 min-prec)
                lhs
                (begin
                  (next!)
                  (let* ([then-e (parse-expr 0)]
                         [_ (expect-op ":")]
                         [else-e (parse-expr 3)])
                    (loop (list 'tern lhs then-e else-e)))))]
           [(string=? op ",")
            (if (< 0 min-prec)
                lhs
                (begin
                  (next!)
                  (let ([rhs (parse-expr 1)])
                    (loop (list 'comma lhs rhs)))))]
           [(op-precedence op)
            => (λ (prec)
                 (if (< prec min-prec)
                     lhs
                     (begin
                       (next!)
                       (let* ([right-assoc? (member op '("**"))]
                              [rhs (parse-expr (if right-assoc? prec (add1 prec)))])
                         (loop (list 'bin op lhs rhs))))))]
           [else lhs])])))

  (define ast (parse-expr 0))
  (when (peek)
    (error 'magicsh "trailing tokens in arithmetic expression: ~a" source))
  ast)

;; ── evaluator ─────────────────────────────────────────────────────────

(define (eval-arith source lookup)
  ;; Returns (values integer-result overrides-hash) where overrides maps
  ;; variable name -> integer for assignments performed in this expression.
  (unless (string? source)
    (error 'eval-arith "expected string, got: ~s" source))
  (define tokens (tokenize source))
  (define ast (parse-arith-tokens tokens source))
  (define overrides (make-hash))
  (define (bool->int b) (if b 1 0))
  (define (normalize-int v)
    (if (exact-integer? v) v (inexact->exact (truncate v))))
  (define (get-value name)
    (cond
      [(hash-has-key? overrides name) (hash-ref overrides name)]
      [else
       (define raw (lookup name))
       (cond
         [(not raw) 0]
         [(number? raw) (normalize-int raw)]
         [(string? raw)
          (define n (arith-literal->number raw))
          (or n 0)]
         [else 0])]))
  (define (set-value! name v)
    (define n (normalize-int v))
    (hash-set! overrides name n)
    n)
  (define (apply-bin op a b)
    (case op
      [("+") (+ a b)]
      [("-") (- a b)]
      [("*") (* a b)]
      [("/") (if (= b 0)
                 (error 'magicsh "division by zero in arithmetic expression")
                 (quotient a b))]
      [("%") (if (= b 0)
                 (error 'magicsh "division by zero in arithmetic expression")
                 (remainder a b))]
      [("**") (expt a b)]
      [("<<") (arithmetic-shift a b)]
      [(">>") (arithmetic-shift a (- b))]
      [("<") (bool->int (< a b))]
      [("<=") (bool->int (<= a b))]
      [(">") (bool->int (> a b))]
      [(">=") (bool->int (>= a b))]
      [("==") (bool->int (= a b))]
      [("!=") (bool->int (not (= a b)))]
      [("&") (bitwise-and a b)]
      [("^") (bitwise-xor a b)]
      [("|") (bitwise-ior a b)]
      [else (error 'magicsh "unsupported arithmetic operator: ~a" op)]))
  (define (compound-bin op)
    (cond
      [(string=? op "+=") "+"]
      [(string=? op "-=") "-"]
      [(string=? op "*=") "*"]
      [(string=? op "/=") "/"]
      [(string=? op "%=") "%"]
      [(string=? op "<<=") "<<"]
      [(string=? op ">>=") ">>"]
      [(string=? op "&=") "&"]
      [(string=? op "^=") "^"]
      [(string=? op "|=") "|"]
      [else #f]))
  (define (eval-node node)
    (case (car node)
      [(num) (cadr node)]
      [(var) (get-value (cadr node))]
      [(un)
       (define op (cadr node))
       (define v (eval-node (caddr node)))
       (case op
         [("+") v]
         [("-") (- v)]
         [("!") (bool->int (= v 0))]
         [("~") (bitwise-not v)]
         [else v])]
      [(bin)
       (define op (cadr node))
       (cond
         [(string=? op "&&")
          (if (= (eval-node (caddr node)) 0)
              0
              (bool->int (not (= (eval-node (cadddr node)) 0))))]
         [(string=? op "||")
          (if (not (= (eval-node (caddr node)) 0))
              1
              (bool->int (not (= (eval-node (cadddr node)) 0))))]
         [else
          (apply-bin op (eval-node (caddr node)) (eval-node (cadddr node)))])]
      [(assign)
       (define op (cadr node))
       (define name (caddr node))
       (define rhs (eval-node (cadddr node)))
       (cond
         [(string=? op "=") (set-value! name rhs)]
         [else
          (define bop (compound-bin op))
          (set-value! name (apply-bin bop (get-value name) rhs))])]
      [(pre)
       (define op (cadr node))
       (define name (caddr node))
       (define delta (if (string=? op "++") 1 -1))
       (set-value! name (+ (get-value name) delta))]
      [(post)
       (define op (cadr node))
       (define name (caddr node))
       (define old (get-value name))
       (define delta (if (string=? op "++") 1 -1))
       (set-value! name (+ old delta))
       old]
      [(tern)
       (if (= (eval-node (cadr node)) 0)
           (eval-node (cadddr node))
           (eval-node (caddr node)))]
      [(comma)
       (eval-node (cadr node))
       (eval-node (caddr node))]
      [else (error 'magicsh "unknown arithmetic node: ~s" node)]))
  (define result (eval-node ast))
  (values result overrides))
