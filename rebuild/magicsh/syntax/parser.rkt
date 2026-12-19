#lang racket

;;; rebuild/magicsh/syntax/parser.rkt - shell parser: tokens -> command-line AST
;;;
;;; Functional recursive descent: every parse function takes an immutable
;;; token list and returns (values result remaining-tokens).  No mutable
;;; cursor or accumulator is used.
;;;
;;; Grammar:
;;;   shell      : line*
;;;   line       : items ['&']
;;;   items      : pipeline (('&&' | '||') pipeline)*
;;;   pipeline   : command (('|' | '|&') command)*
;;;   command    : prefix* (compound | function-def | simple-command)
;;;   prefix     : '!'+ | NAME=VALUE | redirection
;;;   compound   : '{' lines '}' | '[' lines ']' | '(' lines ')'
;;;              | if ... fi | for ... done | while/until ... done
;;;              | case ... esac
;;;   function   : NAME '(' ')' command | 'function' NAME ['(' ')'] command
;;;
;;; Incomplete input (raises shell-incomplete):
;;;   unterminated quotes/substitutions from the lexer, missing redirection
;;;   targets, missing command after connectors, and unterminated compounds.

(require "../ast/model.rkt"
         "lexer.rkt")

(provide parse-shell parse-shell-line shell-incomplete-source?)

;; ── word helpers ──────────────────────────────────────────────────────

(define (assignment-name-and-value wt)
  ;; NAME=VALUE word before the command word; '=' must be unquoted.
  (let loop ([ps (word-token-pieces wt)] [acc ""])
    (cond
      [(null? ps) #f]
      [(not (lit? (car ps))) #f]
      [(lit-quoted? (car ps)) #f]
      [else
       (define txt (lit-text (car ps)))
       (define m (regexp-match #px"^([^=]*)=(.*)$" txt))
       (cond
         [m
          (define name (string-append acc (cadr m)))
          (define rest (caddr m))
          (cond
            [(regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" name)
             (cons name
                   (word-token
                    (append (if (string=? rest "")
                                '()
                                (list (lit rest #f)))
                            (cdr ps))))]
            [else #f])]
         [else (loop (cdr ps) (string-append acc txt))])])))

(define (split-leading-bangs wt)
  ;; Returns (values count remaining-word-token).
  (define (bang-run p)
    (and (lit? p) (not (lit-quoted? p))
         (let loop ([i 0] [s (lit-text p)])
           (if (and (< i (string-length s)) (char=? (string-ref s i) #\!))
               (loop (add1 i) s)
               i))))
  (let loop ([ps (word-token-pieces wt)] [count 0])
    (cond
      [(null? ps) (values count (word-token '()))]
      [else
       (define p (car ps))
       (define k (bang-run p))
       (cond
         [(and k (> k 0))
          (define txt (lit-text p))
          (define rest (substring txt k (string-length txt)))
          (loop (append (if (string=? rest "") '() (list (lit rest #f)))
                        (cdr ps))
                (+ count k))]
         [(and (>= count 1) (lit? p) (not (lit-quoted? p))
               (string=? (lit-text p) ""))
          (loop (cdr ps) count)]
         [else (values count (word-token ps))])])))

(define (plain-word-text wt)
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap (λ (p) (and (lit? p) (not (lit-quoted? p)))) ps)
       (apply string-append (map lit-text ps))))

(define (plain-name wt)
  (define txt (plain-word-text wt))
  (and txt
       (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" txt)
       txt))

(define (function-name wt)
  (define txt (plain-word-text wt))
  (and txt
       (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_-]*$" txt)
       txt))

;; ── token helpers ─────────────────────────────────────────────────────

(define (eof-token? t)
  (eq? (token-kind t) 'eof))

(define (word-token-t? t)
  (eq? (token-kind t) 'word))

(define (op-is? t value)
  (and (token? t) (eq? (token-kind t) 'op) (equal? (token-value t) value)))

(define (token-at toks n)
  (cond
    [(null? toks) (token 'eof #f)]
    [(zero? n) (car toks)]
    [else (token-at (cdr toks) (sub1 n))]))

(define (word-reserved wt)
  (define txt (plain-word-text wt))
  (and txt (string->symbol txt)))

(define (token-reserved t)
  (and (word-token-t? t) (word-reserved (token-value t))))

(define (reserved? t kw)
  (eq? (token-reserved t) kw))

(define reserved-words
  '(if then elif else fi for in do done while until case esac function))

(define (skip-newlines toks)
  (if (eq? (token-kind (car toks)) 'newline)
      (skip-newlines (cdr toks))
      toks))

(define (redir-op? op)
  (or (member op '(">" ">>" "<" "<>" ">&" "<&"))
      (regexp-match? #px"^[0-9]+(<>|<&|>&|>>|>|<)$" op)))

(define (redir-token? t)
  (and (eq? (token-kind t) 'op) (redir-op? (token-value t))))

(define (closing-token? t)
  (and (eq? (token-kind t) 'op)
       (member (token-value t) '("}" "]" ")"))))

(define (line-terminator? t)
  (or (eof-token? t)
      (eq? (token-kind t) 'newline)
      (and (eq? (token-kind t) 'op)
           (member (token-value t) '(";" ";;" "}" "]" ")")))))

(define (command-terminator? t)
  (or (line-terminator? t)
      (and (eq? (token-kind t) 'op)
           (member (token-value t)
                   '("|" "|&" "&&" "||" "&" "}" "]" ")")))))

(define (unexpected-closing-error t)
  (parse-error (format "unexpected closing delimiter: ~a" (token-value t))))

(define (consume-op toks op msg)
  (cond
    [(op-is? (car toks) op) (cdr toks)]
    [(eof-token? (car toks)) (raise-incomplete! msg)]
    [else (parse-error msg)]))

(define (consume-keyword toks kw msg)
  (cond
    [(reserved? (car toks) kw) (cdr toks)]
    [(eof-token? (car toks)) (raise-incomplete! msg)]
    [else (parse-error msg)]))

;; ── redirections ──────────────────────────────────────────────────────

(define (literal-text wt)
  (define ps (word-token-pieces wt))
  (and (andmap lit? ps)
       (apply string-append (map lit-text ps))))

(define (parse-dup-target wt)
  (define txt (literal-text wt))
  (cond
    [(or (not txt) (string=? txt ""))
     (parse-error "expected numeric fd or - for fd redirection")]
    [(member txt '("-" "-1")) -1]
    [else
     (define n (string->number txt))
     (if (and n (exact-nonnegative-integer? n))
         n
         (parse-error (format "invalid fd target: ~a" txt)))]))

(define (parse-redir toks op)
  ;; toks starts at the target token; returns (values redir rest-tokens).
  (define-values (fd kind)
    (cond
      [(string=? op ">") (values 1 ">")]
      [(string=? op ">>") (values 1 ">>")]
      [(string=? op "<") (values 0 "<")]
      [(string=? op "<>") (values 0 "<>")]
      [(string=? op ">&") (values 1 ">&")]
      [(string=? op "<&") (values 0 "<&")]
      [else
       (define m (regexp-match #px"^([0-9]+)(<>|<&|>&|>>|>|<)$" op))
       (unless m (parse-error (format "bad redirection operator: ~a" op)))
       (values (string->number (cadr m)) (caddr m))]))
  (define t (car toks))
  (when (eof-token? t) (raise-incomplete! "missing redirection target"))
  (unless (word-token-t? t) (parse-error "expected redirection target"))
  (define wt (token-value t))
  (define rest (cdr toks))
  (case kind
    [(">") (values (redir 'out fd wt) rest)]
    [(">>") (values (redir 'append fd wt) rest)]
    [("<") (values (redir 'in fd wt) rest)]
    [("<>") (values (redir 'inout fd wt) rest)]
    [else (values (redir 'dup fd (parse-dup-target wt)) rest)]))

(define (parse-trailing-redirs toks)
  (let loop ([toks toks] [acc '()])
    (define t (car toks))
    (if (redir-token? t)
        (let-values ([(r rest) (parse-redir (cdr toks) (token-value t))])
          (loop rest (cons r acc)))
        (values (reverse acc) toks))))

;; ── lines and connectors ──────────────────────────────────────────────

(define (parse-lines toks stop? desc)
  ;; Parse command lines until (stop? token).  Newlines and ';' separate
  ;; lines; EOF before stop is incomplete input.
  (let loop ([toks (skip-newlines toks)] [acc '()])
    (define t (car toks))
    (cond
      [(stop? t) (values (reverse acc) toks)]
      [(eof-token? t) (raise-incomplete! desc)]
      [(op-is? t ";") (loop (skip-newlines (cdr toks)) acc)]
      [(op-is? t "&") (parse-error "unexpected &")]
      [(closing-token? t) (unexpected-closing-error t)]
      [else
       (define-values (cl rest) (parse-command-line toks))
       (loop (skip-newlines rest) (cons cl acc))])))

(define (parse-command-line toks)
  (define-values (items rest) (parse-items toks))
  (cond
    [(op-is? (car rest) "&")
     (values (command-line items #t) (cdr rest))]
    [(line-terminator? (car rest))
     (values (command-line items #f) rest)]
    [else
     (parse-error (format "unexpected token after command: ~a"
                          (token-value (car rest))))]))

(define (parse-items toks)
  (define-values (first rest) (parse-pipeline toks))
  (let loop ([toks rest] [items (list (cons 'start first))])
    (define t (car toks))
    (cond
      [(or (op-is? t "&&") (op-is? t "||"))
       (define conn (if (op-is? t "&&") 'and 'or))
       (define next-toks (skip-newlines (cdr toks)))
       (when (eof-token? (car next-toks))
         (raise-incomplete! (format "expected command after ~a" (token-value t))))
       (define-values (pl rest*) (parse-pipeline next-toks))
       (loop rest* (cons (cons conn pl) items))]
      [else (values (reverse items) toks)])))

(define (parse-pipeline toks)
  (let loop ([toks toks] [cmds '()] [stderr-pipes '()])
    (define-values (cmd rest) (parse-command toks))
    (define cmds* (cons cmd cmds))
    (cond
      [(or (op-is? (car rest) "|") (op-is? (car rest) "|&"))
       (define pipe-stderr? (op-is? (car rest) "|&"))
       (define next-toks (skip-newlines (cdr rest)))
       (when (eof-token? (car next-toks))
         (raise-incomplete! "expected command after |"))
       (loop next-toks cmds* (cons pipe-stderr? stderr-pipes))]
      [else
       (values (pipeline (reverse cmds*) (reverse stderr-pipes)) rest)])))

;; ── commands and compounds ────────────────────────────────────────────

(define (parse-command toks)
  (let loop ([toks toks]
             [words '()]
             [redirs '()]
             [assignments '()]
             [negated? #f]
             [started? #f])
    (define t (car toks))
    (define command-position?
      (and (not started?) (null? words) (null? redirs)))
    (define empty-prefix?
      (and command-position? (null? assignments)))
    (cond
      ;; compound delimiter in command position
      [(and empty-prefix? (or (op-is? t "{") (op-is? t "[") (op-is? t "(")))
       (parse-compound toks negated?)]
      ;; POSIX function definition: NAME ( ) BODY
      [(and empty-prefix? (function-def-name-at toks))
       (parse-function-body (cdr (cddr toks))
                            (function-def-name-at toks))]
      ;; word: bang prefix, reserved word, assignment, or command word
      [(word-token-t? t)
       (define-values (bang-count wt*)
         (if started?
             (values 0 (token-value t))
             (split-leading-bangs (token-value t))))
       (define negated?* (if (odd? bang-count) (not negated?) negated?))
       (define rest (cdr toks))
       (cond
         [(and (not started?) (null? (word-token-pieces wt*)))
          (loop rest words redirs assignments negated?* #f)]
         [else
          (define kw (and empty-prefix? (word-reserved wt*)))
          (cond
            [(eq? kw 'if) (parse-if rest negated?*)]
            [(eq? kw 'for) (parse-for rest negated?*)]
            [(eq? kw 'while) (parse-while rest 'while negated?*)]
            [(eq? kw 'until) (parse-while rest 'until negated?*)]
            [(eq? kw 'case) (parse-case rest negated?*)]
            [(eq? kw 'function) (parse-function-keyword rest negated?*)]
            [(and kw (memq kw reserved-words))
             (parse-error (format "unexpected reserved word: ~a" kw))]
            [else
             (define a (and command-position? (assignment-name-and-value wt*)))
             (cond
               [a (loop rest words redirs (cons a assignments) negated?* #f)]
               [else (loop rest (cons wt* words) redirs assignments
                           negated?* #t)])])])]
      ;; redirection
      [(redir-token? t)
       (define-values (r rest) (parse-redir (cdr toks) (token-value t)))
       (loop rest words (cons r redirs) assignments negated? started?)]
      ;; end of simple command
      [(command-terminator? t)
       (when (and (null? words) (null? redirs) (null? assignments))
         (parse-error "empty command"))
       (values (simple-command (reverse words) (reverse redirs)
                               (reverse assignments) negated?)
               toks)]
      [else
       (parse-error (format "unexpected token: ~a" (token-value t)))])))

(define (parse-compound toks negated?)
  (define open (token-value (car toks)))
  (define close (cond
                  [(string=? open "{") "}"]
                  [(string=? open "[") "]"]
                  [else ")"]))
  (define kind (if (string=? open "{") 'group 'subshell))
  (define-values (lines rest)
    (parse-lines (cdr toks)
                 (λ (t) (op-is? t close))
                 (format "unterminated compound command (expected ~a)" close)))
  (define rest* (consume-op rest close (format "expected ~a" close)))
  (define-values (redirs rest**) (parse-trailing-redirs rest*))
  (when (null? lines) (parse-error "empty compound command"))
  (values (compound-command kind lines redirs negated?) rest**))

;; ── control flow ──────────────────────────────────────────────────────

(define (parse-condition toks kw ctx)
  ;; Parse command lines until reserved keyword kw, then consume kw.
  (define-values (lines rest)
    (parse-lines toks
                 (λ (t) (reserved? t kw))
                 (format "unterminated ~a command (expected ~a)" ctx kw)))
  (when (null? lines)
    (parse-error (format "empty condition in ~a" ctx)))
  (values lines (consume-keyword rest kw (format "~a: expected ~a" ctx kw))))

(define (parse-body toks stop-kws ctx)
  ;; Parse a non-empty command list stopping before one of stop-kws.
  (define-values (lines rest)
    (parse-lines toks
                 (λ (t)
                   (define kw (token-reserved t))
                   (and kw (memq kw stop-kws)))
                 (format "unterminated ~a command" ctx)))
  (when (null? lines)
    (parse-error (format "empty command list in ~a" ctx)))
  (values lines rest))

(define (parse-if toks negated?)
  (define-values (first-cond rest) (parse-condition toks 'then "if"))
  (define-values (first-body rest*)
    (parse-body rest '(elif else fi) "if"))
  (let loop ([toks rest*]
             [branches (list (cons first-cond first-body))]
             [else-lines #f])
    (define t (car toks))
    (cond
      [(reserved? t 'elif)
       (define-values (c r) (parse-condition (cdr toks) 'then "if"))
       (define-values (b r*) (parse-body r '(elif else fi) "if"))
       (loop r* (cons (cons c b) branches) else-lines)]
      [(reserved? t 'else)
       (define-values (el r) (parse-body (cdr toks) '(fi) "if"))
       (define r* (consume-keyword r 'fi "if: expected fi"))
       (define-values (redirs end) (parse-trailing-redirs r*))
       (values (if-command (reverse branches) el redirs negated?) end)]
      [(reserved? t 'fi)
       (define-values (redirs end) (parse-trailing-redirs (cdr toks)))
       (values (if-command (reverse branches) else-lines redirs negated?) end)]
      [(eof-token? t)
       (raise-incomplete! "unterminated if command (expected fi)")]
      [else (parse-error "if: expected elif, else, or fi")])))

(define (parse-for-words toks)
  (define t (car toks))
  (cond
    [(reserved? t 'in)
     (let loop ([toks (cdr toks)] [acc '()])
       (define t (car toks))
       (cond
         [(or (eq? (token-kind t) 'newline) (op-is? t ";"))
          (values (reverse acc) (cdr toks))]
         [(eof-token? t)
          (raise-incomplete! "unterminated for command (expected do)")]
         [(word-token-t? t)
          (loop (cdr toks) (cons (token-value t) acc))]
         [else
          (parse-error (format "unexpected token in for word list: ~a"
                               (token-value t)))]))]
    [(or (reserved? t 'do) (op-is? t ";"))
     (values 'default (if (op-is? t ";") (cdr toks) toks))]
    [(eq? (token-kind t) 'newline)
     (values 'default toks)]
    [(eof-token? t)
     (raise-incomplete! "unterminated for command (expected do)")]
    [else (parse-error "for: expected in or do")]))

(define (parse-for toks negated?)
  (define t (car toks))
  (define var (and (word-token-t? t) (plain-name (token-value t))))
  (unless var
    (if (eof-token? t)
        (raise-incomplete! "unterminated for command (expected variable name)")
        (parse-error "for: expected variable name")))
  (define-values (words rest) (parse-for-words (skip-newlines (cdr toks))))
  (define rest* (consume-keyword (skip-newlines rest) 'do "for: expected do"))
  (define-values (body r) (parse-body rest* '(done) "for"))
  (define r* (consume-keyword r 'done "for: expected done"))
  (define-values (redirs end) (parse-trailing-redirs r*))
  (values (for-command var words body redirs negated?) end))

(define (parse-while toks kind negated?)
  (define name (symbol->string kind))
  (define-values (condition rest) (parse-condition toks 'do name))
  (define-values (body r) (parse-body rest '(done) name))
  (define r* (consume-keyword r 'done (format "~a: expected done" name)))
  (define-values (redirs end) (parse-trailing-redirs r*))
  (values (while-command kind condition body redirs negated?) end))

(define (parse-case-patterns toks acc need-pattern?)
  (define t (car toks))
  (cond
    [(op-is? t ")")
     (when need-pattern?
       (parse-error "case: expected pattern before )"))
     (values (reverse acc) (cdr toks))]
    [(op-is? t "|")
     (when need-pattern?
       (parse-error "case: expected pattern before |"))
     (parse-case-patterns (cdr toks) acc #t)]
    [(word-token-t? t)
     (parse-case-patterns (cdr toks) (cons (token-value t) acc) #f)]
    [(eof-token? t) (raise-incomplete! "unterminated case pattern")]
    [else
     (parse-error (format "unexpected token in case pattern: ~a"
                          (token-value t)))]))

(define (parse-case toks negated?)
  (define t (car toks))
  (unless (word-token-t? t)
    (if (eof-token? t)
        (raise-incomplete! "unterminated case command (expected word)")
        (parse-error "case: expected word")))
  (define subject (token-value t))
  (define rest
    (consume-keyword (skip-newlines (cdr toks)) 'in "case: expected in"))
  (let loop ([toks (skip-newlines rest)] [clauses '()])
    (define t (car toks))
    (cond
      [(eof-token? t)
       (raise-incomplete! "unterminated case command (expected esac)")]
      [(reserved? t 'esac)
       (define-values (redirs rest*) (parse-trailing-redirs (cdr toks)))
       (values (case-command subject (reverse clauses) redirs negated?) rest*)]
      [else
       (define toks* (if (op-is? t "(") (cdr toks) toks))
       (define-values (patterns rest*) (parse-case-patterns toks* '() #t))
       (define-values (body after-body)
         (parse-lines rest*
                      (λ (t) (or (reserved? t 'esac) (op-is? t ";;")))
                      "unterminated case command (expected esac)"))
       (define t2 (car after-body))
       (define next-toks
         (cond
           [(op-is? t2 ";;") (cdr after-body)]
           [(reserved? t2 'esac) after-body]
           [(eof-token? t2)
            (raise-incomplete! "unterminated case command (expected esac)")]
           [else (parse-error "case: expected ;; or esac")]))
       (loop next-toks (cons (cons patterns body) clauses))])))

;; ── function definitions ──────────────────────────────────────────────

(define (function-def-name-at toks)
  (define name
    (and (word-token-t? (car toks))
         (function-name (token-value (car toks)))))
  (and name
       (op-is? (token-at toks 1) "(")
       (op-is? (token-at toks 2) ")")
       name))

(define (parse-function-body toks name)
  (define toks* (skip-newlines toks))
  (when (eof-token? (car toks*))
    (raise-incomplete! (format "unterminated function definition: ~a" name)))
  (define-values (body rest) (parse-command toks*))
  (values (function-def name body) rest))

(define (parse-function-keyword toks negated?)
  (when negated?
    (parse-error "function definition cannot be negated"))
  (define t (car toks))
  (define name (and (word-token-t? t) (function-name (token-value t))))
  (unless name
    (if (eof-token? t)
        (raise-incomplete! "unterminated function definition (expected name)")
        (parse-error "function: expected name")))
  (define rest (cdr toks))
  (define rest*
    (if (op-is? (car rest) "(")
        (consume-op (cdr rest) ")" "function: expected )")
        rest))
  (parse-function-body rest* name))

;; ── entry point ───────────────────────────────────────────────────────

(define (parse-shell source)
  (define-values (lines _)
    (parse-lines (lex-source source) eof-token? "unterminated command"))
  lines)

(define (parse-shell-line source)
  (parse-shell source))

;; Convenience predicate for interactive submit policy: #t only when the
;; parser reports an incomplete (continuable) source, #f for complete input
;; or an ordinary syntax error (which submits and is reported on execution).
(define (shell-incomplete-source? source)
  (with-handlers ([shell-incomplete? (λ (e) #t)]
                  [exn? (λ (e) #f)])
    (parse-shell source)
    #f))
