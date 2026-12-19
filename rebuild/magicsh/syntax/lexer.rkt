#lang racket

;;; rebuild/magicsh/syntax/lexer.rkt - shell lexer: words, quoting, variables, operators, redirections
;;;
;;; Lexer state machine
;;; -------------------
;;; Top-level state is (pos, cmd-pos?, group-depth, rev-tokens).
;;;
;;; Transitions:
;;;   whitespace  advance pos; state unchanged
;;;   newline     emit 'newline; cmd-pos? := #t
;;;   # comment   skip to (but not including) newline; state unchanged
;;;   operator    emit op; update cmd-pos? / group-depth via operator-result
;;;   word        emit 'word; cmd-pos? := #t only for an unquoted !+ prefix
;;;   EOF         emit 'eof and stop
;;;
;;; cmd-pos? controls whether a leading '{' or '[' is a compound delimiter
;;; rather than part of an ordinary argument word.  group-depth counts open
;;; '{ ... }' groups, which controls whether '}' is a delimiter.
;;;
;;; Word scanning composes quoted/escaped/substituted pieces:
;;;   '...'           single-quoted literal (never split/expanded)
;;;   "..."           double-quoted literal + vars/cmdsubs (no splitting)
;;;   \x              escaped literal quoted piece
;;;   `...` / $[...]  command substitution
;;;   $VAR / ${VAR} / $?  variable reference
;;; Unterminated constructs raise shell-incomplete.

(require racket/list
         racket/string
         "../ast/model.rkt")

(provide lex-source)

;; ── characters and operators ──────────────────────────────────────────

(define (space-char? ch)
  (and ch (or (char=? ch #\space) (char=? ch #\tab) (char=? ch #\return))))

(define (word-delimiter? ch)
  (and ch
       (or (space-char? ch)
           (char=? ch #\newline)
           (memv ch '(#\| #\& #\; #\< #\> #\( #\))))))

(define (skip-comment s i n)
  ;; i points at '#'. Return the index of the terminating newline or n.
  (let loop ([j i])
    (if (or (>= j n) (char=? (string-ref s j) #\newline))
        j
        (loop (add1 j)))))

(define (parse-var-at s i n)
  ;; returns (cons name next-i) or #f
  (if (>= i n)
      #f
      (let ([ch (string-ref s i)])
        (cond
          [(char=? ch #\{)
           (let loop ([j (add1 i)])
             (cond
               [(>= j n) (raise-incomplete! "unterminated ${...}")]
               [(char=? (string-ref s j) #\})
                (cons (substring s (add1 i) j) (add1 j))]
               [else (loop (add1 j))]))]
          [(memv ch '(#\? #\# #\@ #\* #\$ #\! #\-))
           (cons (string ch) (add1 i))]
          [(char-numeric? ch)
           ;; $0..$9; multi-digit positional parameters use ${10}.
           (cons (string ch) (add1 i))]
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

(define (parse-backtick-at s i n)
  ;; i points just after opening backtick. Returns (cons source next-i).
  (let loop ([j i] [acc '()])
    (cond
      [(>= j n) (raise-incomplete! "unterminated command substitution")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\`)
          (cons (list->string (reverse acc)) (add1 j))]
         [(char=? ch #\\)
          (cond
            [(>= (add1 j) n) (raise-incomplete! "unterminated command substitution")]
            [else
             (define nx (string-ref s (add1 j)))
             (if (memv nx '(#\` #\\ #\$))
                 (loop (+ j 2) (cons nx acc))
                 (loop (+ j 2) (cons nx (cons #\\ acc))))])]
         [else (loop (add1 j) (cons ch acc))])])))

(define (parse-dollar-bracket-at s i n)
  ;; i points just after "$[". Returns (cons source next-i) where next-i is
  ;; after the matching ']'. Handles nesting and quoted strings.
  (let loop ([j i] [depth 1] [quote #f] [acc '()])
    (cond
      [(>= j n) (raise-incomplete! "unterminated command substitution")]
      [else
       (define ch (string-ref s j))
       (cond
         [quote
          (cond
            [(char=? ch #\\)
             (cond
               [(>= (add1 j) n) (raise-incomplete! "unterminated command substitution")]
               [else (loop (+ j 2) depth quote (cons (string-ref s (add1 j))
                                                     (cons #\\ acc)))])]
            [(char=? ch quote)
             (loop (add1 j) depth #f (cons ch acc))]
            [else (loop (add1 j) depth quote (cons ch acc))])]
         [(or (char=? ch #\') (char=? ch #\"))
          (loop (add1 j) depth ch (cons ch acc))]
         [(char=? ch #\\)
          (cond
            [(>= (add1 j) n) (raise-incomplete! "unterminated command substitution")]
            [else (loop (+ j 2) depth #f (cons (string-ref s (add1 j))
                                               (cons #\\ acc)))])]
         [(char=? ch #\[)
          (loop (add1 j) (add1 depth) #f (cons ch acc))]
         [(char=? ch #\])
          (cond
            [(= depth 1)
             (cons (list->string (reverse acc)) (add1 j))]
            [else (loop (add1 j) (sub1 depth) #f (cons ch acc))])]
         [else (loop (add1 j) depth #f (cons ch acc))])])))

(define (op-at s i n cmd-pos? group-depth)
  (define ch (string-ref s i))
  (cond
    [(char=? ch #\|)
     (cond
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\|)) "||"]
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\&)) "|&"]
       [else "|"])]
    [(char=? ch #\&)
     (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\&))
         "&&" "&")]
    [(char=? ch #\;)
     (if (and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\;))
         ";;"
         ";")]
    [(char=? ch #\() "("]
    [(char=? ch #\)) ")"]
    [(char=? ch #\<)
     (cond
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\>)) "<>"]
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\&)) "<&"]
       [else "<"])]
    [(char=? ch #\>)
     (cond
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\>)) ">>"]
       [(and (< (add1 i) n) (char=? (string-ref s (add1 i)) #\&)) ">&"]
       [else ">"])]
    [(char-numeric? ch)
     (define tail (substring s i))
     (define m (regexp-match #px"^[0-9]+(<>|<&|>&|>>|>|<)" tail))
     (and m (car m))]
    [(char=? ch #\{) (and cmd-pos? "{")]
    [(char=? ch #\}) (and (> group-depth 0) "}")]
    [(char=? ch #\[)
     (and cmd-pos?
          (let ([nx (and (< (add1 i) n) (string-ref s (add1 i)))])
            (and (or (not nx) (space-char? nx) (char=? nx #\newline))
                 "[")))]
    [(char=? ch #\]) "]"]
    [else #f]))

(define (operator-result op cmd-pos? group-depth)
  ;; Returns (values next-cmd-pos? next-group-depth).
  (define next-depth
    (cond
      [(string=? op "{") (add1 group-depth)]
      [(string=? op "}") (max 0 (sub1 group-depth))]
      [else group-depth]))
  (define next-cmd-pos?
    (cond
      ;; connectors/openers begin a fresh command position
      [(member op '("|" "|&" "&&" "||" ";" ";;"
                    "&" "{" "[" "(" ")")) #t]
      ;; closers leave the compound, i.e. no longer at command start
      [(member op '("}" "]")) #f]
      ;; redirections and their fd prefixes do not change command position
      [else cmd-pos?]))
  (values next-cmd-pos? next-depth))

;; ── word scanning ─────────────────────────────────────────────────────

(define (scan-single-quote-at s i n)
  ;; i points just after the opening quote.
  ;; Returns (values lit next-i).
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated single quote")]
      [(char=? (string-ref s j) #\')
       (values (lit (substring s i j) #t) (add1 j))]
      [else (loop (add1 j))])))

(define (scan-double-quote-at s i n)
  ;; i points just after the opening quote.
  ;; Returns (values pieces next-i), pieces in source order.
  (let loop ([j i] [rev-pieces (list (lit "" #t))])
    (cond
      [(>= j n) (raise-incomplete! "unterminated double quote")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\")
          (values (reverse rev-pieces) (add1 j))]
         [(char=? ch #\\)
          (when (>= (add1 j) n) (raise-incomplete! "trailing backslash"))
          (define nx (string-ref s (add1 j)))
          (if (char=? nx #\newline)
              (loop (+ j 2) rev-pieces)
              (loop (+ j 2) (cons (lit (string nx) #t) rev-pieces)))]
         [(char=? ch #\`)
          (define pv (parse-backtick-at s (add1 j) n))
          (loop (cdr pv) (cons (cmdsub (car pv) #f) rev-pieces))]
         [(char=? ch #\$)
          (cond
            [(and (< (add1 j) n)
                  (char=? (string-ref s (add1 j)) #\[))
             (define pv (parse-dollar-bracket-at s (+ j 2) n))
             (loop (cdr pv) (cons (cmdsub (car pv) #f) rev-pieces))]
            [else
             (define pv (parse-var-at s (add1 j) n))
             (if pv
                 (loop (cdr pv) (cons (var (car pv) #f) rev-pieces))
                 (loop (add1 j) (cons (lit "$" #t) rev-pieces)))])]
         [else
          (loop (add1 j) (cons (lit (string ch) #t) rev-pieces))])])))

(define (scan-word s i n group-depth)
  ;; Scan one word starting at i.  Stops at a word delimiter, EOF, or a '}'
  ;; that closes an open group.  Returns (values word-token-or-#f next-i).
  (define (finish started? rev-pieces j)
    (if started?
        (values (word-token (reverse rev-pieces)) j)
        (values #f j)))
  (let loop ([j i] [started? #f] [rev-pieces '()])
    (cond
      [(>= j n) (finish started? rev-pieces j)]
      [else
       (define ch (string-ref s j))
       (cond
         [(and (char=? ch #\}) (> group-depth 0))
          (finish started? rev-pieces j)]
         [(word-delimiter? ch)
          (finish started? rev-pieces j)]
         [(char=? ch #\')
          (define-values (p next-j) (scan-single-quote-at s (add1 j) n))
          (loop next-j #t (cons p rev-pieces))]
         [(char=? ch #\")
          (define-values (ps next-j) (scan-double-quote-at s (add1 j) n))
          (loop next-j #t (append (reverse ps) rev-pieces))]
         [(char=? ch #\\)
          (when (>= (add1 j) n) (raise-incomplete! "trailing backslash"))
          (define nx (string-ref s (add1 j)))
          (if (char=? nx #\newline)
              (loop (+ j 2) #t rev-pieces)
              (loop (+ j 2) #t (cons (lit (string nx) #t) rev-pieces)))]
         [(char=? ch #\`)
          (define pv (parse-backtick-at s (add1 j) n))
          (loop (cdr pv) #t (cons (cmdsub (car pv) #t) rev-pieces))]
         [(char=? ch #\$)
          (cond
            [(and (< (add1 j) n)
                  (char=? (string-ref s (add1 j)) #\[))
             (define pv (parse-dollar-bracket-at s (+ j 2) n))
             (loop (cdr pv) #t (cons (cmdsub (car pv) #t) rev-pieces))]
            [else
             (define pv (parse-var-at s (add1 j) n))
             (if pv
                 (loop (cdr pv) #t (cons (var (car pv) #t) rev-pieces))
                 (loop (add1 j) #t (cons (lit "$" #f) rev-pieces)))])]
         [else
          (loop (add1 j) #t (cons (lit (string ch) #f) rev-pieces))])])))

(define (bang-only-word? wt)
  ;; True when every piece is an unquoted run of '!'.  Such words are
  ;; negation prefixes, so the following token is still in command position.
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap
        (λ (p)
          (and (lit? p) (not (lit-quoted? p))
               (regexp-match? #rx"^!+$" (lit-text p))))
        ps)))

(define (unquoted-literal-text wt)
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap (λ (p) (and (lit? p) (not (lit-quoted? p)))) ps)
       (apply string-append (map lit-text ps))))

(define command-introducing-words
  '("if" "then" "elif" "else" "while" "until" "do"))

(define (word-keeps-command-position? wt old-cmd-pos?)
  ;; Reserved words that introduce a compound list keep the following token
  ;; in command position (so e.g. `if [ ... ]` lexes `[` as a delimiter).
  (or (bang-only-word? wt)
      (and old-cmd-pos?
           (let ([txt (unquoted-literal-text wt)])
             (and txt
                  (let ([stripped (regexp-replace #px"^!+" txt "")])
                    (and (member stripped command-introducing-words) #t)))))))

;; ── top-level lexer loop ──────────────────────────────────────────────

(define (lex-source s)
  (define n (string-length s))
  (let loop ([i 0] [cmd-pos? #t] [group-depth 0] [rev-tokens '()])
    (cond
      [(>= i n)
       (reverse (cons (token 'eof #f) rev-tokens))]
      [else
       (define ch (string-ref s i))
       (cond
         [(space-char? ch)
          (loop (add1 i) cmd-pos? group-depth rev-tokens)]
         [(char=? ch #\newline)
          (loop (add1 i) #t group-depth
                (cons (token 'newline #f) rev-tokens))]
         [(char=? ch #\#)
          (loop (skip-comment s i n) cmd-pos? group-depth rev-tokens)]
         [else
          (define op (op-at s i n cmd-pos? group-depth))
          (cond
            [op
             (define-values (next-cmd-pos? next-group-depth)
               (operator-result op cmd-pos? group-depth))
             (loop (+ i (string-length op)) next-cmd-pos? next-group-depth
                   (cons (token 'op op) rev-tokens))]
            [else
             (define-values (wt next-i) (scan-word s i n group-depth))
             (if wt
                 (loop next-i
                       (word-keeps-command-position? wt cmd-pos?)
                       group-depth
                       (cons (token 'word wt) rev-tokens))
                 ;; Defensive: guarantee progress if a scanner stops without
                 ;; producing a token.
                 (loop (add1 i) cmd-pos? group-depth rev-tokens))])])])))
