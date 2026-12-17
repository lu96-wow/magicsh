#lang racket

;;; magicsh - shell parser: tokens -> command-line AST

(require racket/list
         racket/string
         "ast.rkt"
         "lexer.rkt")

(provide parse-shell parse-shell-line)

(define (op? v vv)
  (and (token? v) (eq? (token-kind v) 'op) (equal? (token-value v) vv)))

(define (parse-shell source)
  (define toks (list->vector (lex-source source)))
  (define pos 0)
  (define (peek) (vector-ref toks pos))
  (define (advance!) (set! pos (add1 pos)))
  (define (at-eof?) (eq? (token-kind (peek)) 'eof))
  (define (skip-newlines!)
    (let loop ()
      (when (eq? (token-kind (peek)) 'newline)
        (advance!)
        (loop))))

  (define (expect-ref-target)
    (when (at-eof?) (incomplete! "missing redirection target"))
    (define t (peek))
    (if (eq? (token-kind t) 'word)
        (begin (advance!) (token-value t))
        (parse-error "expected redirection target")))

  (define (parse-redir op)
    (cond
      [(string=? op ">") (redir 'out 1 (expect-ref-target))]
      [(string=? op ">>") (redir 'append 1 (expect-ref-target))]
      [(string=? op "<") (redir 'in 0 (expect-ref-target))]
      [else
       (define m (regexp-match #px"^([0-9]+)(>&[0-9]+|>>|>)$" op))
       (unless m (parse-error (format "bad redirection operator: ~a" op)))
       (define fd (string->number (cadr m)))
       (define rest (caddr m))
       (cond
         [(string-prefix? rest ">&")
          (define target-fd (string->number (substring rest 2)))
          (redir 'dup fd target-fd)]
         [(string=? rest ">>") (redir 'append fd (expect-ref-target))]
         [else (redir 'out fd (expect-ref-target))])]))

  (define (redir-op? op)
    (and (or (member op '(">" ">>" "<"))
             (regexp-match? #px"^[0-9]+(>&[0-9]+|>>|>)$" op))
         #t))

  (define (command-terminator? t)
    (or (eq? (token-kind t) 'eof)
        (eq? (token-kind t) 'newline)
        (and (eq? (token-kind t) 'op)
             (member (token-value t) '("|" "&&" "||" ";" "&")))))

  (define (parse-command)
    (define words '())
    (define redirs '())
    (let loop ()
      (define t (peek))
      (cond
        [(eq? (token-kind t) 'word)
         (set! words (cons (token-value t) words))
         (advance!)
         (loop)]
        [(and (eq? (token-kind t) 'op) (redir-op? (token-value t)))
         (define op (token-value t))
         (advance!)
         (set! redirs (cons (parse-redir op) redirs))
         (loop)]
        [(command-terminator? t)
         (when (and (null? words) (null? redirs))
           (parse-error "empty command"))
         (simple-command (reverse words) (reverse redirs))]
        [else
         (parse-error (format "unexpected token: ~a" (token-value t)))])))

  (define (parse-pipeline)
    (define cmds (list (parse-command)))
    (let loop ([cs cmds])
      (define t (peek))
      (if (op? t "|")
          (begin
            (advance!)
            (skip-newlines!)
            (when (at-eof?) (incomplete! "expected command after |"))
            (loop (cons (parse-command) cs)))
          (pipeline (reverse cs)))))

  (define (parse-items)
    (define first (parse-pipeline))
    (let loop ([items (list (cons 'start first))])
      (define t (peek))
      (cond
        [(op? t "&&")
         (advance!)
         (skip-newlines!)
         (when (at-eof?) (incomplete! "expected command after &&"))
         (loop (cons (cons 'and (parse-pipeline)) items))]
        [(op? t "||")
         (advance!)
         (skip-newlines!)
         (when (at-eof?) (incomplete! "expected command after ||"))
         (loop (cons (cons 'or (parse-pipeline)) items))]
        [else (reverse items)])))

  (let loop ([lines '()])
    (skip-newlines!)
    (cond
      [(at-eof?)
       (reverse lines)]
      [(op? (peek) ";")
       (advance!)
       (loop lines)]
      [(op? (peek) "&")
       (parse-error "unexpected &")]
      [else
       (define items (parse-items))
       (define t (peek))
       (cond
         [(eq? (token-kind t) 'eof)
          (reverse (cons (command-line items #f) lines))]
         [(eq? (token-kind t) 'newline)
          (advance!)
          (loop (cons (command-line items #f) lines))]
         [(op? t ";")
          (advance!)
          (loop (cons (command-line items #f) lines))]
         [(op? t "&")
          (advance!)
          (define cl (command-line items #t))
          (define next (peek))
          (cond
            [(eq? (token-kind next) 'eof)
             (reverse (cons cl lines))]
            [(eq? (token-kind next) 'newline)
             (advance!)
             (loop (cons cl lines))]
            [(op? next ";")
             (advance!)
             (loop (cons cl lines))]
            [else
             ;; "a & b": start the next command line immediately
             (loop (cons cl lines))])]
         [else
          (parse-error (format "unexpected token after command: ~a" (token-value t)))])])))

(define (parse-shell-line source)
  (parse-shell source))
