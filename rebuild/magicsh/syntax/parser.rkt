#lang racket

;;; rebuild/magicsh/syntax/parser.rkt - shell parser: tokens -> command-line AST
;;;
;;; Functional recursive descent: every parse function takes an immutable
;;; token list and returns (values result remaining-tokens).  No mutable
;;; cursor or accumulator is used.
;;;
;;; Grammar:
;;;   shell      : line*
;;;   line       : pipeline ['&'] | pipeline (('&&' | '||') pipeline)+
;;;                (background '&' is limited to a single pipeline)
;;;   pipeline   : command (('|' | '|&') command)*
;;;   command    : prefix* (compound | function-def | simple-command)
;;;   prefix     : '!'+ | NAME=VALUE | redirection
;;;   compound   : '{' lines '}' | '(' lines ')'
;;;              | if ... fi | for ... done | while/until ... done
;;;              | case ... esac
;;;   function   : NAME '(' ')' command | 'function' NAME ['(' ')'] command
;;;
;;; Incomplete input (raises shell-incomplete):
;;;   unterminated quotes/substitutions from the lexer, missing redirection
;;;   targets, missing command after connectors, and unterminated compounds.

(require racket/list
         "../ast/model.rkt"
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

(define (bang-only-word? wt)
  ;; Negation is the reserved word `!` (possibly repeated as separate `!`
  ;; words).  `!foo` is an ordinary command name, not negation.
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap (lambda (p)
                 (and (lit? p)
                      (not (lit-quoted? p))
                      (regexp-match? #rx"^!+$" (lit-text p))))
               ps)))

(define (split-leading-bangs wt)
  ;; Returns (values count remaining-word-token).  Only an all-bang word is
  ;; treated as shell negation; attached text such as `!foo` stays a command.
  (if (bang-only-word? wt)
      (values (apply + (map (lambda (p) (string-length (lit-text p)))
                            (word-token-pieces wt)))
              (word-token '()))
      (values 0 wt)))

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
  (or (member op '(">" ">>" "<" "<>" ">&" "<&" "&>" "&>>" ">|"
                   "<<" "<<-" "<<<"))
      (regexp-match? #px"^[0-9]+(<<<|<<-|<<|<>|<&|>&|>>|>\\||>|<)$" op)))

(define (redir-token? t)
  (and (eq? (token-kind t) 'op) (redir-op? (token-value t))))

(define (closing-token? t)
  (and (eq? (token-kind t) 'op)
       (member (token-value t) '("}" ")"))))

(define (line-terminator? t)
  (or (eof-token? t)
      (eq? (token-kind t) 'newline)
      (and (eq? (token-kind t) 'op)
           (member (token-value t) '(";" ";;" "}" ")")))))

(define (command-terminator? t)
  (or (line-terminator? t)
      (and (eq? (token-kind t) 'op)
           (member (token-value t)
                   '("|" "|&" "&&" "||" "&" "}" ")")))))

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
  ;; toks starts at the target token; returns (values redir-list rest-tokens).
  ;; Compound forms like &>file expand into two primitive redirections.
  (define-values (fd kind force-both?)
    (cond
      [(string=? op ">") (values 1 ">" #f)]
      [(string=? op ">|") (values 1 ">|" #f)]
      [(string=? op ">>") (values 1 ">>" #f)]
      [(string=? op "<") (values 0 "<" #f)]
      [(string=? op "<>") (values 0 "<>" #f)]
      [(string=? op ">&") (values 1 ">&" #f)]
      [(string=? op "<&") (values 0 "<&" #f)]
      [(string=? op "&>") (values 1 ">" #t)]
      [(string=? op "&>>") (values 1 ">>" #t)]
      [(string=? op "<<") (values 0 "<<" #f)]
      [(string=? op "<<-") (values 0 "<<" #f)]
      [(string=? op "<<<") (values 0 "<<<" #f)]
      [else
       (define m (regexp-match #px"^([0-9]+)(<<<|<<-|<<|<>|<&|>&|>>|>\\||>|<)$" op))
       (unless m (parse-error (format "bad redirection operator: ~a" op)))
       (define k (caddr m))
       (values (string->number (cadr m))
               (cond
                 [(string=? k "<<-") "<<"]
                 [else k])
               #f)]))
  (define t (car toks))
  (when (eof-token? t) (raise-incomplete! "missing redirection target"))
  (unless (word-token-t? t) (parse-error "expected redirection target"))
  (define wt (token-value t))
  (define rest (cdr toks))
  (define primitive
    (case kind
      [(">") (list (redir 'out fd wt))]
      [(">|") (list (redir 'clobber fd wt))]
      [(">>") (list (redir 'append fd wt))]
      [("<") (list (redir 'in fd wt))]
      [("<>") (list (redir 'inout fd wt))]
      [("<<") (list (redir 'heredoc fd wt))]
      [("<<<") (list (redir 'herestring fd wt))]
      [(">&" "<&") (list (redir 'dup fd wt))]
      [else (parse-error (format "bad redirection operator: ~a" op))]))
  (values (if force-both?
              (append primitive (list (redir 'dup 2 1)))
              primitive)
          rest))

(define (parse-trailing-redirs toks)
  (let loop ([toks toks] [acc '()])
    (define t (car toks))
    (if (redir-token? t)
        (let-values ([(rs rest) (parse-redir (cdr toks) (token-value t))])
          (loop rest (cons rs acc)))
        (values (apply append (reverse acc)) toks))))

;; ── here-document attachment ──────────────────────────────────────────

(define (attach-redirs redirs bodies)
  ;; Consume here-document bodies in lexical order for heredoc redirections.
  (let loop ([rs redirs] [bs bodies] [acc '()])
    (cond
      [(null? rs) (values (reverse acc) bs)]
      [else
       (define r (car rs))
       (if (eq? (redir-kind r) 'heredoc)
           (cond
             [(null? bs) (parse-error "missing here-document body")]
             [else
              (define spec (car bs))
              (define strip? (car spec))
              (define quoted? (cadr spec))
              (define text (caddr spec))
              (define parts
                (if quoted?
                    (word-token (list (lit text #t)))
                    (scan-heredoc-fragment text)))
              (define new-r
                (redir 'heredoc (redir-fd r)
                       (heredoc-body parts (not quoted?) strip?)))
              (loop (cdr rs) (cdr bs) (cons new-r acc))])
           (loop (cdr rs) bs (cons r acc)))])))

(define (attach-lines lines bodies)
  (attach-lines-to-bodies lines bodies))

(define (attach-command cmd bodies)
  (cond
    [(simple-command? cmd)
     (define-values (rs bs) (attach-redirs (simple-command-redirs cmd) bodies))
     (values (struct-copy simple-command cmd [redirs rs]) bs)]
    [(direct-command? cmd)
     (define-values (rs bs) (attach-redirs (direct-command-redirs cmd) bodies))
     (values (struct-copy direct-command cmd [redirs rs]) bs)]
    [(arith-command? cmd)
     (define-values (rs bs) (attach-redirs (arith-command-redirs cmd) bodies))
     (values (struct-copy arith-command cmd [redirs rs]) bs)]
    [(arith-for-command? cmd)
     (define-values (body bs1) (attach-lines (arith-for-command-body cmd) bodies))
     (define-values (rs bs2) (attach-redirs (arith-for-command-redirs cmd) bs1))
     (values (struct-copy arith-for-command cmd [body body] [redirs rs]) bs2)]
    [(compound-command? cmd)
     (define-values (lines bs1) (attach-lines (compound-command-lines cmd) bodies))
     (define-values (rs bs2) (attach-redirs (compound-command-redirs cmd) bs1))
     (values (struct-copy compound-command cmd
                          [lines lines]
                          [redirs rs])
             bs2)]
    [(if-command? cmd)
     (define-values (branches bs1)
       (let loop ([bs (if-command-branches cmd)] [rest bodies] [acc '()])
         (cond
           [(null? bs) (values (reverse acc) rest)]
           [else
            (define-values (cond-lines r1)
              (attach-lines (car (car bs)) rest))
            (define-values (body-lines r2)
              (attach-lines (cdr (car bs)) r1))
            (loop (cdr bs) r2
                  (cons (cons cond-lines body-lines) acc))])))
     (define-values (else-lines bs2)
       (if (if-command-else-lines cmd)
           (attach-lines (if-command-else-lines cmd) bs1)
           (values #f bs1)))
     (define-values (rs bs3) (attach-redirs (if-command-redirs cmd) bs2))
     (values (struct-copy if-command cmd
                          [branches branches]
                          [else-lines else-lines]
                          [redirs rs])
             bs3)]
    [(for-command? cmd)
     (define-values (body bs1) (attach-lines (for-command-body cmd) bodies))
     (define-values (rs bs2) (attach-redirs (for-command-redirs cmd) bs1))
     (values (struct-copy for-command cmd [body body] [redirs rs]) bs2)]
    [(while-command? cmd)
     (define-values (cond-lines bs1) (attach-lines (while-command-condition cmd) bodies))
     (define-values (body bs2) (attach-lines (while-command-body cmd) bs1))
     (define-values (rs bs3) (attach-redirs (while-command-redirs cmd) bs2))
     (values (struct-copy while-command cmd
                          [condition cond-lines]
                          [body body]
                          [redirs rs])
             bs3)]
    [(case-command? cmd)
     (define-values (clauses bs1)
       (let loop ([cs (case-command-clauses cmd)] [rest bodies] [acc '()])
         (cond
           [(null? cs) (values (reverse acc) rest)]
           [else
            (define-values (body r1) (attach-lines (cdr (car cs)) rest))
            (loop (cdr cs) r1 (cons (cons (car (car cs)) body) acc))])))
     (define-values (rs bs2) (attach-redirs (case-command-redirs cmd) bs1))
     (values (struct-copy case-command cmd [clauses clauses] [redirs rs]) bs2)]
    [(function-def? cmd)
     (define-values (body bs) (attach-command (function-def-body cmd) bodies))
     (values (struct-copy function-def cmd [body body]) bs)]
    [else (values cmd bodies)]))

(define (attach-pipeline pl bodies)
  (define cmds (pipeline-commands pl))
  (let loop ([cs cmds] [bs bodies] [acc '()])
    (cond
      [(null? cs)
       (values (pipeline (reverse acc) (pipeline-stderr-pipes pl)) bs)]
      [else
       (define-values (cmd bs*) (attach-command (car cs) bs))
       (loop (cdr cs) bs* (cons cmd acc))])))

(define (attach-command-line cl bodies)
  (define items (command-line-items cl))
  (let loop ([its items] [bs bodies] [acc '()])
    (cond
      [(null? its)
       (values (command-line (reverse acc) (command-line-background? cl)) bs)]
      [else
       (define-values (pl bs*) (attach-pipeline (cdr (car its)) bs))
       (loop (cdr its) bs* (cons (cons (car (car its)) pl) acc))])))

(define (attach-lines-to-bodies lines bodies)
  (let loop ([ls lines] [bs bodies] [acc '()])
    (cond
      [(null? ls) (values (reverse acc) bs)]
      [else
       (define-values (cl bs*) (attach-command-line (car ls) bs))
       (loop (cdr ls) bs* (cons cl acc))])))

;; ── lines and connectors ──────────────────────────────────────────────

(define (parse-lines toks stop? desc)
  ;; Parse command lines until (stop? token).  Newlines and ';' separate
  ;; lines; here-document bodies are attached to all command lines on the
  ;; physical line that produced the terminating newline token.
  (let loop ([toks toks] [acc '()] [line-acc '()])
    (define t (car toks))
    (cond
      [(and (eq? (token-kind t) 'newline) (null? line-acc))
       (loop (cdr toks) acc '())]
      [(stop? t)
       (define new-lines (reverse line-acc))
       (values (reverse (append (reverse new-lines) acc)) toks)]
      [(eof-token? t)
       (if (pair? line-acc)
           (let ([new-lines (reverse line-acc)])
             (values (reverse (append (reverse new-lines) acc)) toks))
           (raise-incomplete! desc))]
      [(op-is? t ";") (loop (cdr toks) acc line-acc)]
      [(op-is? t "&") (parse-error "unexpected &")]
      [(closing-token? t) (unexpected-closing-error t)]
      [(eq? (token-kind t) 'newline)
       (define raw-bodies (token-value t))
       (define bodies (and (pair? raw-bodies) raw-bodies))
       (define lines-in (reverse line-acc))
       (define-values (new-lines leftover)
         (if bodies
             (attach-lines-to-bodies lines-in bodies)
             (values lines-in '())))
       (when (pair? leftover)
         (parse-error "unused here-document body"))
       (loop (cdr toks)
             (append (reverse new-lines) acc)
             '())]
      [else
       (define-values (cl rest) (parse-command-line toks))
       (loop rest acc (cons cl line-acc))])))

(define (parse-command-line toks)
  (define-values (items rest) (parse-items toks))
  (cond
    [(op-is? (car rest) "&")
     (unless (and (= (length items) 1)
                  (eq? (caar items) 'start))
       (parse-error "background compound lists (&&/|| with &) are not supported"))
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
      [(and empty-prefix? (or (op-is? t "{") (op-is? t "(")))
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
            [(eq? kw 'function)
             (parse-function-keyword rest negated?*)]
            [(and kw (memq kw reserved-words))
             (parse-error (format "unexpected reserved word: ~a" kw))]
            [else
             (define a (and command-position? (assignment-name-and-value wt*)))
             (cond
               [a (loop rest words redirs (cons a assignments) negated?* #f)]
               [else (loop rest (cons wt* words) redirs assignments
                           negated?* #t)])])])]
      ;; arithmetic command ((...))
      [(eq? (token-kind t) 'arith)
       (define-values (rs rest) (parse-trailing-redirs (cdr toks)))
       (values (arith-command (token-value t) negated? rs) rest)]
      ;; redirection
      [(redir-token? t)
       (define-values (rs rest) (parse-redir (cdr toks) (token-value t)))
       (loop rest words (append (reverse rs) redirs) assignments
             negated? started?)]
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

(define (split-arith-for-expr source)
  (define parts (string-split source ";"))
  (when (> (length parts) 3)
    (parse-error "for ((...)): expected at most 3 expressions"))
  (define padded
    (append parts (make-list (- 3 (length parts)) "")))
  (values (car padded) (cadr padded) (caddr padded)))

(define (parse-for toks negated?)
  (define t (car toks))
  (cond
    [(eq? (token-kind t) 'arith)
     (define-values (init cond update) (split-arith-for-expr (token-value t)))
     (define rest (skip-newlines (cdr toks)))
     (define rest* (if (op-is? (car rest) ";") (cdr rest) rest))
     (define rest** (consume-keyword (skip-newlines rest*) 'do "for: expected do"))
     (define-values (body r) (parse-body rest** '(done) "for"))
     (define r* (consume-keyword r 'done "for: expected done"))
     (define-values (redirs end) (parse-trailing-redirs r*))
     (values (arith-for-command init cond update body redirs negated?) end)]
    [else
     (parse-for-classic toks negated?)]))

(define (parse-for-classic toks negated?)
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
       (loop (skip-newlines next-toks) (cons (cons patterns body) clauses))])))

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

;; ── command-substitution normalization ────────────────────────────────

(define (resolve-cmdsub-piece p)
  (cond
    [(cmdsub? p)
     (if (cmdsub-program p)
         p
         (let ([prog (parse-shell (cmdsub-source p))])
           (cmdsub (cmdsub-source p) prog (cmdsub-split? p))))]
    [(param? p)
     (define operand (param-operand p))
     (if (word-token? operand)
         (struct-copy param p [operand (resolve-word-token operand)])
         p)]
    [else p]))

(define (resolve-word-token wt)
  (word-token (map resolve-cmdsub-piece
                   (word-token-pieces wt))))

(define (resolve-redir r)
  (define target (redir-target r))
  (define target*
    (cond
      [(word-token? target) (resolve-word-token target)]
      [(heredoc-body? target)
       (struct-copy heredoc-body target
                    [parts (resolve-word-token (heredoc-body-parts target))])]
      [else target]))
  (struct-copy redir r [target target*]))

(define (resolve-redirs rs)
  (map resolve-redir rs))

(define (resolve-pipeline pl)
  (pipeline (map resolve-command (pipeline-commands pl))
            (pipeline-stderr-pipes pl)))

(define (resolve-command-line cl)
  (define items
    (for/list ([it (in-list (command-line-items cl))])
      (cons (car it) (resolve-pipeline (cdr it)))))
  (command-line items (command-line-background? cl)))

(define (resolve-lines lines)
  (map resolve-command-line lines))

(define (resolve-command cmd)
  (cond
    [(simple-command? cmd)
     (struct-copy simple-command cmd
                  [words (map resolve-word-token
                              (simple-command-words cmd))]
                  [redirs (resolve-redirs (simple-command-redirs cmd))]
                  [assignments
                   (for/list ([a (in-list (simple-command-assignments cmd))])
                     (cons (car a) (resolve-word-token (cdr a))))])]
    [(direct-command? cmd)
     (struct-copy direct-command cmd
                  [redirs (resolve-redirs (direct-command-redirs cmd))])]
    [(compound-command? cmd)
     (struct-copy compound-command cmd
                  [lines (resolve-lines (compound-command-lines cmd))]
                  [redirs (resolve-redirs (compound-command-redirs cmd))])]
    [(if-command? cmd)
     (struct-copy if-command cmd
                  [branches
                   (for/list ([b (in-list (if-command-branches cmd))])
                     (cons (resolve-lines (car b))
                           (resolve-lines (cdr b))))]
                  [else-lines (and (if-command-else-lines cmd)
                                   (resolve-lines (if-command-else-lines cmd)))]
                  [redirs (resolve-redirs (if-command-redirs cmd))])]
    [(for-command? cmd)
     (struct-copy for-command cmd
                  [words (if (eq? (for-command-words cmd) 'default)
                             'default
                             (map resolve-word-token
                                  (for-command-words cmd)))]
                  [body (resolve-lines (for-command-body cmd))]
                  [redirs (resolve-redirs (for-command-redirs cmd))])]
    [(while-command? cmd)
     (struct-copy while-command cmd
                  [condition (resolve-lines (while-command-condition cmd))]
                  [body (resolve-lines (while-command-body cmd))]
                  [redirs (resolve-redirs (while-command-redirs cmd))])]
    [(case-command? cmd)
     (struct-copy case-command cmd
                  [word (resolve-word-token (case-command-word cmd))]
                  [clauses
                   (for/list ([cl (in-list (case-command-clauses cmd))])
                     (cons (map resolve-word-token (car cl))
                           (resolve-lines (cdr cl))))]
                  [redirs (resolve-redirs (case-command-redirs cmd))])]
    [(function-def? cmd)
     (struct-copy function-def cmd
                  [body (resolve-command (function-def-body cmd))])]
    [(arith-command? cmd)
     (struct-copy arith-command cmd
                  [redirs (resolve-redirs (arith-command-redirs cmd))])]
    [(arith-for-command? cmd)
     (struct-copy arith-for-command cmd
                  [body (resolve-lines (arith-for-command-body cmd))]
                  [redirs (resolve-redirs (arith-for-command-redirs cmd))])]
    [else cmd]))

;; ── entry point ───────────────────────────────────────────────────────

(define (parse-shell source)
  (define-values (lines _)
    (parse-lines (lex-source source) eof-token? "unterminated command"))
  (resolve-lines lines))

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
