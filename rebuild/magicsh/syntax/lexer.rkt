#lang racket

;;; rebuild/magicsh/syntax/lexer.rkt - shell lexer: words, quoting, variables, operators, redirections
;;;
;;; Word scanning composes quoted/escaped/substituted pieces:
;;;   '...'           single-quoted literal (never split/expanded)
;;;   $'...'          ANSI-C quoted literal (decoded, never split/expanded)
;;;   "..."           double-quoted literal + vars/cmdsubs (no splitting)
;;;   \x              escaped literal quoted piece
;;;   `...` / $(...)  command substitution
;;;   $VAR / ${VAR} / $? / ${VAR:-word} ...  parameter references/expansions
;;; Unterminated constructs raise shell-incomplete.

(require racket/list
         racket/string
         "../ast/model.rkt")

(provide lex-source scan-word-fragment scan-heredoc-fragment)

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

;; ── variable / brace scanning ─────────────────────────────────────────

(define (simple-var-name? s)
  (or (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" s)
      (regexp-match? #px"^[0-9]+$" s)
      (and (= (string-length s) 1)
           (memv (string-ref s 0) '(#\? #\# #\@ #\* #\$ #\! #\-)))))

(define (parse-var-at s i n)
  ;; i points just after '$' (non-brace form).  Returns (cons name next-i) or #f.
  (if (>= i n)
      #f
      (let ([ch (string-ref s i)])
        (cond
          [(char=? ch #\{) #f]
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

;; ── balanced scanners (for command substitutions and ${...}) ─────────

(define (find-single-quote-end s i n)
  ;; i points just after opening quote; returns index after closing quote.
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated single quote")]
      [(char=? (string-ref s j) #\') (add1 j)]
      [else (loop (add1 j))])))

(define (find-backtick-end s i n)
  ;; i points just after opening backtick; returns index after closing backtick.
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated command substitution")]
      [(char=? (string-ref s j) #\\)
       (if (>= (add1 j) n)
           (raise-incomplete! "unterminated command substitution")
           (loop (+ j 2)))]
      [(char=? (string-ref s j) #\`) (add1 j)]
      [else (loop (add1 j))])))

(define (find-ansi-c-quote-end s i n)
  ;; i points just after opening quote of $'...'; returns after closing quote.
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated $'...' quote")]
      [(char=? (string-ref s j) #\\)
       (if (>= (add1 j) n)
           (raise-incomplete! "unterminated $'...' quote")
           (loop (+ j 2)))]
      [(char=? (string-ref s j) #\') (add1 j)]
      [else (loop (add1 j))])))

(define (find-double-quote-end s i n)
  ;; i points just after opening double quote; returns index after closing quote.
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated double quote")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\") (add1 j)]
         [(char=? ch #\\)
          (if (>= (add1 j) n)
              (raise-incomplete! "unterminated double quote")
              (loop (+ j 2)))]
         [(char=? ch #\$)
          (cond
            [(and (< (add1 j) n) (char=? (string-ref s (add1 j)) #\())
             (loop (find-cmdsub-end s (+ j 2) n))]
            [else (loop (add1 j))])]
         [(char=? ch #\`) (loop (find-backtick-end s (add1 j) n))]
         [else (loop (add1 j))])])))

(define (comment-start-char? ch)
  (and ch (or (char-whitespace? ch)
              (memv ch '(#\; #\| #\& #\( #\) #\< #\>)))))

(define (find-cmdsub-end s i n)
  ;; i points just after "$("; returns index after matching ")".
  ;;
  ;; The scanner is shell-aware enough to skip constructs whose contents are
  ;; not bare balanced parentheses:
  ;;   * quotes / escapes / comments / backticks / ${...}
  ;;   * nested $(...) and $((...)) / ((...)) arithmetic
  ;;   * here-document bodies (skip lines until delimiter at the newline)
  ;;   * case pattern lists: the ')' closing a pattern does not close a paren
  (define (set-top-phase stack phase)
    (if (null? stack)
        stack
        (cons (list phase (cadr (car stack))) (cdr stack))))

  ;; Update case frames after scanning an unquoted/plain-or-other word.
  (define (update-case stack txt cmd-pos? depth)
    (define stack1
      (if (null? stack)
          stack
          (let ([phase (car (car stack))]
                [base (cadr (car stack))])
            (cond
              [(eq? phase 'need-word) (set-top-phase stack 'need-in)]
              [(eq? phase 'need-in)
               (if (and txt (string=? txt "in"))
                   (set-top-phase stack 'pattern)
                   stack)]
              [(eq? phase 'pattern)
               (if (and txt (string=? txt "esac"))
                   (cdr stack)
                   stack)]
              [(and (eq? phase 'body)
                    (= depth base)
                    cmd-pos?
                    txt
                    (string=? txt "esac"))
               (cdr stack)]
              [else stack]))))
    (cond
      [(and txt
            (string=? txt "case")
            cmd-pos?
            (or (null? stack1)
                (not (memq (car (car stack1)) '(need-word need-in pattern)))))
       (cons (list 'need-word depth) stack1)]
      [else stack1]))

  (let loop ([j i] [depth 1] [cmd-pos? #t] [case-stack '()] [pending '()])
    (cond
      [(>= j n) (raise-incomplete! "unterminated command substitution")]
      [else
       (define ch (string-ref s j))
       (define nx (and (< (add1 j) n) (string-ref s (add1 j))))
       (cond
         [(char=? ch #\\)
          (loop (+ j 2) depth cmd-pos? case-stack pending)]
         [(space-char? ch)
          (loop (add1 j) depth cmd-pos? case-stack pending)]
         [(char=? ch #\newline)
          (cond
            [(pair? pending)
             (define-values (_bodies next-j)
               (consume-pending-heredocs s (add1 j) n pending))
             (loop next-j depth #t case-stack '())]
            [else
             (loop (add1 j) depth #t case-stack pending)])]
         [(char=? ch #\#)
          (loop (skip-comment s j n) depth cmd-pos? case-stack pending)]
         [(char=? ch #\')
          (loop (find-single-quote-end s (add1 j) n)
                depth #f case-stack pending)]
         [(char=? ch #\")
          (loop (find-double-quote-end s (add1 j) n)
                depth #f case-stack pending)]
         [(char=? ch #\`)
          (loop (find-backtick-end s (add1 j) n)
                depth #f case-stack pending)]
         [(and (char=? ch #\$) nx (char=? nx #\())
          (cond
            [(and (< (+ j 2) n)
                  (char=? (string-ref s (+ j 2)) #\())
             (define-values (_src next-j)
               (scan-arith-command-at s (add1 j) n))
             (loop next-j depth #f case-stack pending)]
            [else
             (define end (find-cmdsub-end s (+ j 2) n))
             (loop end depth #f case-stack pending)])]
         [(and (char=? ch #\$) nx (char=? nx #\{))
          (define-values (_content next-j) (parse-brace-at s (+ j 2) n))
          (loop next-j depth #f case-stack pending)]
         [(and (char=? ch #\$) nx (char=? nx #\'))
          (loop (find-ansi-c-quote-end s (+ j 2) n)
                depth #f case-stack pending)]
         [(and (char=? ch #\() nx (char=? nx #\))
               cmd-pos?)
          (define-values (_src next-j) (scan-arith-command-at s j n))
          (loop next-j depth #f case-stack pending)]
         [(char=? ch #\()
          (if (and (pair? case-stack)
                   (eq? (car (car case-stack)) 'pattern))
              ;; optional leading '(' of a case pattern
              (loop (add1 j) depth cmd-pos? case-stack pending)
              (loop (add1 j) (add1 depth) #t case-stack pending))]
         [(char=? ch #\))
          (cond
            [(and (pair? case-stack)
                  (eq? (car (car case-stack)) 'pattern))
             ;; closes the case pattern list, not a parenthesized group
             (loop (add1 j) depth #t
                   (cons (list 'body (cadr (car case-stack)))
                         (cdr case-stack))
                   pending)]
            [(= depth 1) (add1 j)]
            [else
             (loop (add1 j) (sub1 depth) #f case-stack pending)])]
         [(and (char=? ch #\<) nx (char=? nx #\<)
               (not (and (< (+ j 2) n)
                         (char=? (string-ref s (+ j 2)) #\<))))
          ;; here-document operator: record delimiter; body is skipped at
          ;; the next newline by consume-pending-heredocs.
          (define strip? (and (< (+ j 2) n)
                              (char=? (string-ref s (+ j 2)) #\-)))
          (define op-len (if strip? 3 2))
          (define k
            (let ws ([k (+ j op-len)])
              (if (and (< k n)
                       (let ([c (string-ref s k)])
                         (or (char=? c #\space)
                             (char=? c #\tab)
                             (char=? c #\return))))
                  (ws (add1 k))
                  k)))
          (define-values (wt k*)
            (if (>= k n)
                (values #f k)
                (scan-word s k n 0)))
          (cond
            [(not wt) (loop k depth cmd-pos? case-stack pending)]
            [else
             (define-values (delim quoted?) (delimiter-from-word wt))
             (loop k* depth cmd-pos? case-stack
                   (append pending (list (list strip? quoted? delim))))])]
         [(or (char=? ch #\<) (char=? ch #\>))
          (define op-len
            (cond
              [(and nx (memv nx '(#\< #\> #\& #\| #\=))) 2]
              [else 1]))
          (loop (+ j op-len) depth cmd-pos? case-stack pending)]
         [(or (char=? ch #\;) (char=? ch #\&) (char=? ch #\|))
          (cond
            [(and (char=? ch #\;) nx (char=? nx #\;))
             (define stack1
               (if (and (pair? case-stack)
                        (eq? (car (car case-stack)) 'body)
                        (= depth (cadr (car case-stack))))
                   (cons (list 'pattern (cadr (car case-stack)))
                         (cdr case-stack))
                   case-stack))
             (loop (+ j 2) depth #t stack1 pending)]
            [(and (char=? ch #\&) nx (char=? nx #\&))
             (loop (+ j 2) depth #t case-stack pending)]
            [(and (char=? ch #\|) nx (char=? nx #\|))
             (loop (+ j 2) depth #t case-stack pending)]
            [(and (char=? ch #\|) nx (char=? nx #\&))
             (loop (+ j 2) depth #t case-stack pending)]
            [else
             (loop (add1 j) depth #t case-stack pending)])]
         [else
          (define-values (wt next-j) (scan-word s j n 0))
          (cond
            [(not wt) (loop (add1 j) depth cmd-pos? case-stack pending)]
            [else
             (define txt (unquoted-literal-text wt))
             (define case-stack* (update-case case-stack txt cmd-pos? depth))
             (define next-cmd-pos?
               (cond
                 [(and txt (string=? txt "{")) #t]
                 [(and txt (string=? txt "}")) #f]
                 [else (word-keeps-command-position? wt cmd-pos?)]))
             (loop next-j depth next-cmd-pos? case-stack* pending)])])])))

(define (find-bracket-end s i n)
  ;; i points just after "$[" or "["; returns after matching "]".
  (let loop ([j i] [depth 1] [prev #f])
    (cond
      [(>= j n) (raise-incomplete! "unterminated arithmetic expansion")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\\) (loop (+ j 2) depth #\\)]
         [(char=? ch #\') (loop (find-single-quote-end s (add1 j) n) depth #\')]
         [(char=? ch #\") (loop (find-double-quote-end s (add1 j) n) depth #\")]
         [(char=? ch #\[) (loop (add1 j) (add1 depth) ch)]
         [(char=? ch #\])
          (if (= depth 1) (add1 j) (loop (add1 j) (sub1 depth) ch))]
         [else (loop (add1 j) depth ch)])])))

(define (scan-arith-command-at s i n)
  ;; i points at the first '(' of a command-position "((" arithmetic command.
  ;; Returns (values source next-index-after-" ))").
  (define start (+ i 2))
  (let loop ([j start] [depth 0])
    (cond
      [(>= j n) (raise-incomplete! "unterminated arithmetic command")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\\) (loop (+ j 2) depth)]
         [(char=? ch #\') (loop (find-single-quote-end s (add1 j) n) depth)]
         [(char=? ch #\") (loop (find-double-quote-end s (add1 j) n) depth)]
         [(char=? ch #\() (loop (add1 j) (add1 depth))]
         [(char=? ch #\))
          (cond
            [(> depth 0) (loop (add1 j) (sub1 depth))]
            [(and (< (add1 j) n) (char=? (string-ref s (add1 j)) #\)))
             (values (substring s start j) (+ j 2))]
            [else (raise-incomplete! "unterminated arithmetic command")])]
         [else (loop (add1 j) depth)])])))

(define (parse-brace-at s i n)
  ;; i points just after "${".  Returns (values content next-index-after-}).
  (let loop ([j i] [depth 1])
    (cond
      [(>= j n) (raise-incomplete! "unterminated ${...}")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\\) (loop (+ j 2) depth)]
         [(char=? ch #\')
          (loop (find-single-quote-end s (add1 j) n) depth)]
         [(char=? ch #\")
          (loop (find-double-quote-end s (add1 j) n) depth)]
         [(char=? ch #\`)
          (loop (find-backtick-end s (add1 j) n) depth)]
         [(and (char=? ch #\$)
               (< (add1 j) n))
          (define nx (string-ref s (add1 j)))
          (cond
            [(char=? nx #\() (loop (find-cmdsub-end s (+ j 2) n) depth)]
            [(char=? nx #\[) (loop (find-bracket-end s (+ j 2) n) depth)]
            [else (loop (add1 j) depth)])]
         [(char=? ch #\{) (loop (add1 j) (add1 depth))]
         [(char=? ch #\})
          (if (= depth 1)
              (values (substring s i j) (add1 j))
              (loop (add1 j) (sub1 depth)))]
         [else (loop (add1 j) depth)])])))

;; ── command substitution / ANSI-C quoting ─────────────────────────────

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

(define (safe-int->char n)
  (if (and (exact-integer? n)
           (<= 0 n)
           (<= n #x10FFFF)
           (not (and (<= #xD800 n) (<= n #xDFFF))))
      (integer->char n)
      (integer->char #xFFFD)))

(define (hex-digit? ch) (or (char-numeric? ch) (memv (char-downcase ch) '(#\a #\b #\c #\d #\e #\f))))
(define (octal-digit? ch) (and (char>=? ch #\0) (char<=? ch #\7)))

(define (read-radix-digits s j n pred max-count)
  (let loop ([k j] [cnt 0] [acc '()])
    (if (and (< k n) (< cnt max-count) (pred (string-ref s k)))
        (loop (add1 k) (add1 cnt) (cons (string-ref s k) acc))
        (values (list->string (reverse acc)) k))))

(define (scan-ansi-c-at s i n)
  ;; i points just after the opening quote of $'...'.
  ;; Returns (values decoded-string next-i-after-closing-quote).
  (let loop ([j i] [rev '()])
    (cond
      [(>= j n) (raise-incomplete! "unterminated $'...' quote")]
      [else
       (define ch (string-ref s j))
       (cond
         [(char=? ch #\') (values (list->string (reverse rev)) (add1 j))]
         [(char=? ch #\\)
          (when (>= (add1 j) n) (raise-incomplete! "unterminated $'...' quote"))
          (define nx (string-ref s (add1 j)))
          (cond
            [(char=? nx #\a) (loop (+ j 2) (cons #\u0007 rev))]
            [(char=? nx #\b) (loop (+ j 2) (cons #\backspace rev))]
            [(or (char=? nx #\e) (char=? nx #\E)) (loop (+ j 2) (cons #\u001B rev))]
            [(char=? nx #\f) (loop (+ j 2) (cons #\u000C rev))]
            [(char=? nx #\n) (loop (+ j 2) (cons #\newline rev))]
            [(char=? nx #\r) (loop (+ j 2) (cons #\return rev))]
            [(char=? nx #\t) (loop (+ j 2) (cons #\tab rev))]
            [(char=? nx #\v) (loop (+ j 2) (cons #\u000B rev))]
            [(char=? nx #\\) (loop (+ j 2) (cons #\\ rev))]
            [(char=? nx #\') (loop (+ j 2) (cons #\' rev))]
            [(char=? nx #\") (loop (+ j 2) (cons #\" rev))]
            [(char=? nx #\?) (loop (+ j 2) (cons #\? rev))]
            [(char=? nx #\newline) (loop (+ j 2) rev)]
            [(char=? nx #\x)
             (define-values (digits k) (read-radix-digits s (+ j 2) n hex-digit? 2))
             (if (string=? digits "")
                 (loop (+ j 2) (cons #\x (cons #\\ rev)))
                 (loop k (cons (safe-int->char (string->number digits 16)) rev)))]
            [(char=? nx #\u)
             (define-values (digits k) (read-radix-digits s (+ j 2) n hex-digit? 4))
             (if (string=? digits "")
                 (loop (+ j 2) (cons #\u (cons #\\ rev)))
                 (loop k (cons (safe-int->char (string->number digits 16)) rev)))]
            [(char=? nx #\U)
             (define-values (digits k) (read-radix-digits s (+ j 2) n hex-digit? 8))
             (if (string=? digits "")
                 (loop (+ j 2) (cons #\U (cons #\\ rev)))
                 (loop k (cons (safe-int->char (string->number digits 16)) rev)))]
            [(char=? nx #\c)
             (if (>= (+ j 2) n)
                 (raise-incomplete! "unterminated $'...' quote")
                 (loop (+ j 3)
                       (cons (integer->char
                              (bitwise-and (char->integer (char-upcase (string-ref s (+ j 2))))
                                           #x1F))
                             rev)))]
            [(octal-digit? nx)
             (define-values (digits k) (read-radix-digits s (+ j 1) n octal-digit? 3))
             (loop k (cons (safe-int->char (string->number digits 8)) rev))]
            [else (loop (+ j 2) (cons nx (cons #\\ rev)))])]
         [else (loop (add1 j) (cons ch rev))])])))

;; ── operators ─────────────────────────────────────────────────────────

(define (op-at s i n cmd-pos? group-depth)
  (define ch (string-ref s i))
  (define (has-next? k) (< (+ i k) n))
  (define (next-is? k c) (and (has-next? k) (char=? (string-ref s (+ i k)) c)))
  (cond
    [(char=? ch #\|)
     (cond
       [(next-is? 1 #\|) "||"]
       [(next-is? 1 #\&) "|&"]
       [else "|"])]
    [(char=? ch #\&)
     (cond
       [(next-is? 1 #\&) "&&"]
       [(next-is? 1 #\>)
        (if (next-is? 2 #\>) "&>>" "&>")]
       [else "&"])]
    [(char=? ch #\;)
     (if (next-is? 1 #\;) ";;" ";")]
    [(char=? ch #\() "("]
    [(char=? ch #\)) ")"]
    [(char=? ch #\<)
     (cond
       [(next-is? 1 #\<)
        (cond
          [(next-is? 2 #\<) "<<<"]
          [(next-is? 2 #\-) "<<-"]
          [else "<<"])]
       [(next-is? 1 #\>) "<>"]
       [(next-is? 1 #\&) "<&"]
       [else "<"])]
    [(char=? ch #\>)
     (cond
       [(next-is? 1 #\>) ">>"]
       [(next-is? 1 #\&) ">&"]
       [(next-is? 1 #\|) ">|"]
       [else ">"])]
    [(char-numeric? ch)
     (define tail (substring s i))
     (define m (regexp-match #px"^[0-9]+(<<<|<<-|<<|<>|<&|>&|>>|>\\||>|<)" tail))
     (and m (car m))]
    [(char=? ch #\{) (and cmd-pos? "{")]
    [(char=? ch #\}) (and (> group-depth 0) "}")]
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
                    "&" "{" "(" ")")) #t]
      ;; closers leave the compound, i.e. no longer at command start
      [(member op '("}")) #f]
      ;; redirections and their fd prefixes do not change command position
      [else cmd-pos?]))
  (values next-cmd-pos? next-depth))

;; ── word scanning ─────────────────────────────────────────────────────

(define (scan-single-quote-at s i n)
  ;; i points just after the opening quote.  Returns (values lit next-i).
  (let loop ([j i])
    (cond
      [(>= j n) (raise-incomplete! "unterminated single quote")]
      [(char=? (string-ref s j) #\')
       (values (lit (substring s i j) #t) (add1 j))]
      [else (loop (add1 j))])))

(define (parse-param-name-at s idx)
  (define n (string-length s))
  (cond
    [(>= idx n) (values #f idx)]
    [else
     (define ch (string-ref s idx))
     (cond
       [(or (char-alphabetic? ch) (char=? ch #\_))
        (let loop ([k (add1 idx)])
          (if (and (< k n)
                   (let ([c (string-ref s k)])
                     (or (char-alphabetic? c)
                         (char-numeric? c)
                         (char=? c #\_))))
              (loop (add1 k))
              (values (substring s idx k) k)))]
       [(char-numeric? ch)
        (let loop ([k (add1 idx)])
          (if (and (< k n) (char-numeric? (string-ref s k)))
              (loop (add1 k))
              (values (substring s idx k) k)))]
       [(memv ch '(#\? #\# #\@ #\* #\$ #\! #\-))
        (values (string ch) (add1 idx))]
       [else (values #f idx)])]))

(define (parse-param-content-ir content)
  ;; Parse the text inside ${...} into (values name op operand).
  (define n (string-length content))
  (define (tail s start) (substring s start (string-length s)))
  (cond
    [(and (> n 1) (char=? (string-ref content 0) #\#))
     (define-values (name k) (parse-param-name-at content 1))
     (cond
       [(and name (= k n)) (values name 'length #f)]
       [else (parse-error (format "unsupported parameter expansion: ${~a}" content))])]
    [else
     (define-values (name k) (parse-param-name-at content 0))
     (unless name
       (parse-error (format "unsupported parameter expansion: ${~a}" content)))
     (define rest (tail content k))
     (define rlen (string-length rest))
     (define (starts-with? prefix)
       (and (>= rlen (string-length prefix))
            (string=? (substring rest 0 (string-length prefix)) prefix)))
     (define (brace-op op-name op-symbol prefix-len)
       (values name op-symbol
               (let ([raw (substring rest prefix-len rlen)])
                 (if (string=? raw "") (word-token '()) (scan-word-fragment raw)))))
     (cond
       [(string=? rest "") (values name 'ref #f)]
       [(starts-with? ":-") (brace-op ":-" ':- 2)]
       [(starts-with? ":=") (brace-op ":=" ':= 2)]
       [(starts-with? ":?") (brace-op ":?" ':? 2)]
       [(starts-with? ":+") (brace-op ":+" ':+ 2)]
       [(starts-with? "##") (brace-op "##" 'trim-prefix-long 2)]
       [(starts-with? "%%") (brace-op "%%" 'trim-suffix-long 2)]
       [(starts-with? "-") (brace-op "-" '- 1)]
       [(starts-with? "=") (brace-op "=" '= 1)]
       [(starts-with? "?") (brace-op "?" '? 1)]
       [(starts-with? "+") (brace-op "+" '+ 1)]
       [(starts-with? "#") (brace-op "#" 'trim-prefix 1)]
       [(starts-with? "%") (brace-op "%" 'trim-suffix 1)]
       [(starts-with? ":") (values name 'substring (substring rest 1 rlen))]
       [else
        (parse-error (format "unsupported parameter expansion: ${~a}" content))])]))

(define (scan-dollar-piece s i n split? allow-ansi?)
  ;; i points at '$'.  Returns (values piece-or-#f next-i).
  (define j (add1 i))
  (cond
    [(>= j n) (values #f (add1 i))]
    [else
     (define nx (string-ref s j))
     (cond
       [(and allow-ansi? (char=? nx #\'))
        (define-values (txt nxt) (scan-ansi-c-at s (add1 j) n))
        (values (lit txt #t) nxt)]
       [(char=? nx #\{)
        (define-values (content nxt) (parse-brace-at s (add1 j) n))
        (cond
          [(string=? content "")
           (parse-error "empty parameter expansion ${}")]
          [(simple-var-name? content)
           (values (var content split?) nxt)]
          [else
           (define-values (name op operand) (parse-param-content-ir content))
           (values (param name op operand split?) nxt)])]
       [(char=? nx #\()
        (cond
          [(and (< (add1 j) n) (char=? (string-ref s (add1 j)) #\())
           ;; $((...)) arithmetic expansion: use the command scanner starting
           ;; at the same first '(' position, then drop the leading "((".
           (define-values (_whole end) (scan-arith-command-at s j n))
           (define src-start (+ j 2))
           (define src-end (- end 2))
           (values (arith-exp (substring s src-start src-end) split?) end)]
          [else
           (define end (find-cmdsub-end s (add1 j) n))
           (values (cmdsub (substring s (add1 j) (sub1 end)) #f split?) end)])]
       [(char=? nx #\[)
        (define end (find-bracket-end s (add1 j) n))
        (values (arith-exp (substring s (add1 j) (sub1 end)) split?) end)]
       [else
        (define pv (parse-var-at s j n))
        (if pv
            (values (var (car pv) split?) (cdr pv))
            (values #f (add1 i)))])]))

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
          (cond
            [(char=? nx #\newline) (loop (+ j 2) rev-pieces)]
            [(memv nx '(#\$ #\" #\\ #\`))
             (loop (+ j 2) (cons (lit (string nx) #t) rev-pieces))]
            [else
             (loop (+ j 2) (cons (lit (string #\\ nx) #t) rev-pieces))])]
         [(char=? ch #\`)
          (define pv (parse-backtick-at s (add1 j) n))
          (loop (cdr pv) (cons (cmdsub (car pv) #f #f) rev-pieces))]
         [(char=? ch #\$)
          (define-values (piece next-j) (scan-dollar-piece s j n #f #f))
          (if piece
              (loop next-j (cons piece rev-pieces))
              (loop next-j (cons (lit "$" #t) rev-pieces)))]
         [else
          (loop (add1 j) (cons (lit (string ch) #t) rev-pieces))])])))

(define (scan-word s i n group-depth [literal-all? #f])
  ;; Scan one word starting at i.  Stops at a word delimiter, EOF, or a '}'
  ;; that closes an open group (unless literal-all? is #t, used for ${...}
  ;; operator words).  Returns (values word-token-or-#f next-i).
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
         [(and (not literal-all?) (char=? ch #\}) (> group-depth 0))
          (finish started? rev-pieces j)]
         [(and (not literal-all?) (word-delimiter? ch))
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
          (loop (cdr pv) #t (cons (cmdsub (car pv) #f #t) rev-pieces))]
         [(char=? ch #\$)
          (define-values (piece next-j) (scan-dollar-piece s j n #t #t))
          (if piece
              (loop next-j #t (cons piece rev-pieces))
              (loop next-j #t (cons (lit "$" #f) rev-pieces)))]
         [else
          (loop (add1 j) #t (cons (lit (string ch) #f) rev-pieces))])])))

(define (scan-word-fragment text)
  ;; Scan an entire string as one shell word (no field delimiters), used to
  ;; expand ${var:-word} operands.  Whitespace stays part of the word.
  (unless (string? text)
    (error 'scan-word-fragment "expected string, got: ~s" text))
  (define n (string-length text))
  (define-values (wt next-j) (scan-word text 0 n 0 #t))
  (unless (= next-j n)
    (error 'scan-word-fragment "fragment not fully consumed: ~s" text))
  (or wt (word-token '())))

;; ── here-document support ─────────────────────────────────────────────

(define (piece-source-text p)
  (cond
    [(lit? p) (lit-text p)]
    [(var? p) (string-append "$" (var-name p))]
    [(param? p)
     (define op (param-op p))
     (define operand (param-operand p))
     (define operand-text
       (cond
         [(word-token? operand)
          (apply string-append (map piece-source-text (word-token-pieces operand)))]
         [(string? operand) operand]
         [else ""]))
     (string-append
      "${"
      (case op
        [(length) (string-append "#" (param-name p))]
        [(ref) (param-name p)]
        [(trim-prefix) (string-append (param-name p) "#" operand-text)]
        [(trim-prefix-long) (string-append (param-name p) "##" operand-text)]
        [(trim-suffix) (string-append (param-name p) "%" operand-text)]
        [(trim-suffix-long) (string-append (param-name p) "%%" operand-text)]
        [(substring) (string-append (param-name p) ":" operand-text)]
        [else (string-append (param-name p) (symbol->string op) operand-text)])
      "}")]
    [(cmdsub? p) (string-append "$(" (cmdsub-source p) ")")]
    [else ""]))

(define (delimiter-from-word wt)
  ;; Returns (values delimiter-text quoted?)
  (define ps (word-token-pieces wt))
  (values (apply string-append (map piece-source-text ps))
          (and (ormap (λ (p) (and (lit? p) (lit-quoted? p))) ps) #t)))

(define (read-heredoc-body s i n strip-tabs? delimiter)
  ;; Reads lines from i until a line equal to delimiter.  Returns
  ;; (values body-text next-index-after-delimiter-line).
  (let loop ([j i] [rev-lines '()])
    (cond
      [(>= j n) (raise-incomplete! "unterminated here-document")]
      [else
       (define nl
         (let find ([k j])
           (cond
             [(>= k n) #f]
             [(char=? (string-ref s k) #\newline) k]
             [else (find (add1 k))])))
       (define raw-line (substring s j (or nl n)))
       (define line (if strip-tabs?
                        (regexp-replace #px"^\t+" raw-line "")
                        raw-line))
       (cond
         [(string=? line delimiter)
          (values (apply string-append (reverse rev-lines))
                  (if nl (add1 nl) n))]
         [(not nl)
          (raise-incomplete! "unterminated here-document")]
         [else
          (loop (add1 nl) (cons (string-append line "\n") rev-lines))])])))

(define (consume-pending-heredocs s i n pending)
  ;; pending entries: (list strip-tabs? quoted? delimiter) in source order.
  ;; Returns (values bodies next-index), bodies entries:
  ;;   (list strip-tabs? quoted? body-text)
  (let loop ([idx i] [ps pending] [acc '()])
    (if (null? ps)
        (values (reverse acc) idx)
        (let* ([spec (car ps)]
               [strip? (car spec)]
               [quoted? (cadr spec)]
               [delim (caddr spec)])
          (define-values (body next)
            (read-heredoc-body s idx n strip? delim))
          (loop next (cdr ps)
                (cons (list strip? quoted? body) acc))))))

(define (scan-heredoc-fragment text)
  ;; Expandable here-document body behaves like double-quoted text: quotes are
  ;; literal, backslash escapes $, `, \ and newline, and $/` substitutions work.
  (unless (string? text)
    (error 'scan-heredoc-fragment "expected string, got: ~s" text))
  (define n (string-length text))
  (let loop ([j 0] [rev '()])
    (cond
      [(>= j n) (word-token (reverse rev))]
      [else
       (define ch (string-ref text j))
       (cond
         [(char=? ch #\\)
          (if (>= (add1 j) n)
              (loop (add1 j) (cons (lit "\\" #t) rev))
              (let ([nx (string-ref text (add1 j))])
                (cond
                  [(char=? nx #\newline) (loop (+ j 2) rev)]
                  [(memv nx '(#\$ #\` #\\))
                   (loop (+ j 2) (cons (lit (string nx) #t) rev))]
                  [else
                   (loop (+ j 2) (cons (lit (string #\\ nx) #t) rev))])))]
         [(char=? ch #\`)
          (define pv (parse-backtick-at text (add1 j) n))
          (loop (cdr pv) (cons (cmdsub (car pv) #f #f) rev))]
         [(char=? ch #\$)
          (define-values (piece next-j) (scan-dollar-piece text j n #f #f))
          (if piece
              (loop next-j (cons piece rev))
              (loop next-j (cons (lit "$" #t) rev)))]
         [else
          (loop (add1 j) (cons (lit (string ch) #t) rev))])])))

;; ── top-level lexer loop ──────────────────────────────────────────────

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
  '("if" "then" "elif" "else" "while" "until" "do" "for"))

(define (word-keeps-command-position? wt old-cmd-pos?)
  ;; Reserved words that introduce a compound list keep the following token
  ;; in command position (so e.g. `if [ ... ]` lexes `[` as a word still).
  (or (bang-only-word? wt)
      (and old-cmd-pos?
           (let ([txt (unquoted-literal-text wt)])
             (and txt
                  (let ([stripped (regexp-replace #px"^!+" txt "")])
                    (and (member stripped command-introducing-words) #t)))))))

 (define (lex-source s)
  (define n (string-length s))
  ;; fn-mode tracks the non-POSIX `function NAME [()] compound-command` form:
  ;;   #f -> after `function` keyword 'expect-name -> 'body (after name).
  ;; The lexer must keep command position active after the name so `{` is
  ;; recognized as the group opener rather than part of a word.
  (let loop ([i 0] [cmd-pos? #t] [group-depth 0] [rev-tokens '()]
             [pending '()] [await-delim #f] [fn-mode #f])
    (cond
      [(>= i n)
       (cond
         [await-delim (raise-incomplete! "missing here-document delimiter")]
         [(pair? pending)
          (raise-incomplete! "unterminated here-document")]
         [else (reverse (cons (token 'eof #f) rev-tokens))])]
      [else
       (define ch (string-ref s i))
       (cond
         [(space-char? ch)
          (loop (add1 i) cmd-pos? group-depth rev-tokens pending await-delim fn-mode)]
         [(char=? ch #\newline)
          (cond
            [await-delim (raise-incomplete! "missing here-document delimiter")]
            [(pair? pending)
             (define-values (bodies next-i)
               (consume-pending-heredocs s (add1 i) n pending))
             (loop next-i #t group-depth
                   (cons (token 'newline bodies) rev-tokens)
                   '() #f fn-mode)]
            [else
             (loop (add1 i) #t group-depth
                   (cons (token 'newline #f) rev-tokens)
                   pending await-delim fn-mode)])]
         [(char=? ch #\#)
          (loop (skip-comment s i n) cmd-pos? group-depth rev-tokens
                pending await-delim fn-mode)]
         [(and cmd-pos?
               (char=? ch #\()
               (< (add1 i) n)
               (char=? (string-ref s (add1 i)) #\())
          (define-values (source next-i) (scan-arith-command-at s i n))
          (loop next-i #f group-depth
                (cons (token 'arith source) rev-tokens)
                pending await-delim #f)]
         [else
          (define op (op-at s i n cmd-pos? group-depth))
          (cond
            [op
             (define-values (next-cmd-pos? next-group-depth)
               (operator-result op cmd-pos? group-depth))
             ;; Here-document operators may carry a numeric fd prefix, so
             ;; classify by suffix.  <<< is a here-string (no following body).
             (define heredoc-kind
               (cond
                 [(string-suffix? op "<<-") 'strip]
                 [(string-suffix? op "<<<") #f]
                 [(string-suffix? op "<<") 'normal]
                 [else #f]))
             (define next-fn-mode
               (cond
                 [(and (eq? fn-mode 'body) (member op '("(" ")")))
                  'body]
                 [(eq? fn-mode 'body) #f]
                 [(eq? fn-mode 'expect-name) #f]
                 [else #f]))
             (define next-cmd-pos?*
               (cond
                 [(and (eq? fn-mode 'body) (member op '("(" ")"))) #t]
                 [else next-cmd-pos?]))
             (loop (+ i (string-length op)) next-cmd-pos?* next-group-depth
                   (cons (token 'op op) rev-tokens)
                   pending
                   heredoc-kind
                   next-fn-mode)]
            [else
             (define-values (wt next-i) (scan-word s i n group-depth))
             (if wt
                 (let-values ([(pending* await*)
                               (if await-delim
                                   (let-values ([(delim quoted?)
                                                 (delimiter-from-word wt)])
                                     (values (append pending
                                                     (list (list (eq? await-delim 'strip)
                                                                 quoted?
                                                                 delim)))
                                             #f))
                                   (values pending #f))])
                   (define wt-text
                     (and (not await-delim) (unquoted-literal-text wt)))
                   (define-values (next-cmd-pos?* next-fn-mode*)
                     (cond
                       [(and (not await-delim) (eq? fn-mode 'expect-name))
                        (values #t 'body)]
                       [(and (not await-delim) (eq? fn-mode 'body))
                        (values (word-keeps-command-position? wt #t) #f)]
                       [(and (not await-delim)
                             cmd-pos?
                             wt-text
                             (string=? wt-text "function"))
                        (values #t 'expect-name)]
                       [else
                        (values (word-keeps-command-position? wt cmd-pos?) #f)]))
                   (loop next-i
                         next-cmd-pos?*
                         group-depth
                         (cons (token 'word wt) rev-tokens)
                         pending* await*
                         next-fn-mode*))
                 ;; Defensive: guarantee progress if a scanner stops without
                 ;; producing a token.
                 (loop (add1 i) cmd-pos? group-depth rev-tokens
                       pending await-delim fn-mode))])])])))
