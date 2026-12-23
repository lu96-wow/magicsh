#lang racket

;;; rebuild/magicsh/editor/shell-scan.rkt - pure shell input scanner (brackets, quotes, variables, keywords)
;;;
;;; Mirrors editor/repl-scan.rkt for shell input mode.  Produces semantic role
;;; layers only (no colors / ANSI):
;;;
;;;   bracket roles : bracket-depth-N / -bracket / -match
;;;   syntax roles  : syntax-comment / syntax-string / syntax-number
;;;                   syntax-variable / syntax-operator / syntax-keyword-*
;;;   word roles    : word-color-N (djb2 same-word coloring for bare words)
;;;
;;; The scanner is tolerant: unterminated quotes/command substitutions are a
;;; display state (they still color) and never raise.  Shell completeness for
;;; Enter remains the parser's job (syntax/parser.rkt shell-incomplete-source?).
;;;
;;; Brackets inside quotes, comments, escapes, variables, and command
;;; substitutions do not affect the bracket stack.  Bracket pairing is strict
;;; (stack top + matching type), matching edit-tui's shared bracket model.

(provide
 (struct-out shell-scan)
 scan-shell-text
 shell-scan-complete?
 shell-scan-pair-map
 shell-role-at
 shell-syntax-role-at
 shell-word-role-at
 shell-pair-at
 shell-match-positions
 shell-scan->role-lines
 shell-scan->matched-role-lines
 shell-scan->syntax-role-lines
 shell-scan->word-role-lines
 shell-keyword-role)

(require racket/list
         racket/string
         "highlight/bracket-roles.rkt"
         "highlight/scan-common.rkt"
         "highlight/word-color.rkt"
         (only-in "model/text.rkt" string->lines))

;; ── shell keyword tables ──────────────────────────────────────────────

(define shell-control-keywords
  '("if" "then" "elif" "else" "fi"
    "for" "in" "do" "done"
    "while" "until" "case" "esac" "select"
    "break" "continue" "return"))

(define shell-def-keywords
  '("function" "source" "." "eval" "export" "unset" "set" "shift"
    "local" "readonly" "declare" "typeset" "command" "builtin"
    "exit" "trap" "alias" "unalias"))

(define shell-builtins
  '("echo" "pwd" "cd" "true" "false" "help" "test"
    "jobs" "fg" "bg" "wait" "kill"))

(define shell-control-set
  (for/hash ([w (in-list shell-control-keywords)]) (values w #t)))
(define shell-def-set
  (for/hash ([w (in-list shell-def-keywords)]) (values w #t)))
(define shell-builtin-set
  (for/hash ([w (in-list shell-builtins)]) (values w #t)))

(define (shell-keyword-role word)
  (cond
    [(hash-has-key? shell-control-set word) 'syntax-keyword-control]
    [(hash-has-key? shell-def-set word) 'syntax-keyword-def]
    [(hash-has-key? shell-builtin-set word) 'syntax-keyword]
    [else #f]))

;; ── scanner ───────────────────────────────────────────────────────────

(struct shell-state (quote-mode) #:transparent)

(struct shell-scan
  (roles        ; bracket roles
   pairmap      ; (line . col) -> (line . col)
   completeness
   errors
   syntax-roles ; syntax roles
   word-roles)  ; word-color roles for bare words
  #:transparent)

(define (shell-scan-complete? s) (shell-scan-completeness s))
(define (shell-scan-pair-map s) (shell-scan-pairmap s))

(define (paint-bracket! roles line i level)
  (when (>= level 0)
    (vector-set! (vector-ref roles line) i (bracket-bracket-role level))))

(define (space-char? ch)
  (and ch (or (char=? ch #\space) (char=? ch #\tab) (char=? ch #\return))))

;; operators that also delimit shell words; brackets are handled separately.
(define (shell-op-at line i n)
  (define ch (string-ref line i))
  (define (next?) (and (< (add1 i) n) (string-ref line (add1 i))))
  (cond
    [(char=? ch #\|)
     (cond [(and (next?) (char=? (next?) #\|)) "||"]
           [(and (next?) (char=? (next?) #\&)) "|&"]
           [else "|"])]
    [(char=? ch #\&)
     (if (and (next?) (char=? (next?) #\&)) "&&" "&")]
    [(char=? ch #\;)
     (if (and (next?) (char=? (next?) #\;)) ";;" ";")]
    [(char=? ch #\<)
     (cond [(and (next?) (char=? (next?) #\>)) "<>"]
           [(and (next?) (char=? (next?) #\&)) "<&"]
           [else "<"])]
    [(char=? ch #\>)
     (cond [(and (next?) (char=? (next?) #\>)) ">>"]
           [(and (next?) (char=? (next?) #\&)) ">&"]
           [else ">"])]
    [(char=? ch #\=) "="]
    [else #f]))

(define (bracket-char? ch)
  (or (open-bracket? ch) (close-bracket? ch)))

(define (bare-word-char? ch)
  (and (not (space-char? ch))
       (not (memv ch '(#\| #\& #\; #\< #\> #\= #\$
                       #\( #\) #\[ #\] #\{ #\}
                       #\' #\" #\` #\\)))))

(define (scan-bare-end line i n)
  (let loop ([k i])
    (if (and (< k n) (bare-word-char? (string-ref line k)))
        (loop (add1 k))
        k)))

(define (number-word? s)
  (define n (string-length s))
  (and (positive? n)
       (let loop ([i 0])
         (cond
           [(>= i n) #t]
           [(char-numeric? (string-ref s i)) (loop (add1 i))]
           [else #f]))))

;; `$VAR` / `${VAR}` / `$?` / `$@` ... on a single line; returns end index or #f.
(define (dollar-end line i n)
  (define j (add1 i))
  (cond
    [(>= j n) #f]
    [else
     (define ch (string-ref line j))
     (cond
       [(char=? ch #\{)
        (let loop ([k (add1 j)])
          (cond
            [(>= k n) n]
            [(char=? (string-ref line k) #\}) (add1 k)]
            [else (loop (add1 k))]))]
       [(memv ch '(#\? #\# #\@ #\* #\$ #\! #\-)) (add1 j)]
       [(char-numeric? ch) (add1 j)]
       [(or (char-alphabetic? ch) (char=? ch #\_))
        (let loop ([k (add1 j)])
          (if (and (< k n)
                   (let ([c (string-ref line k)])
                     (or (char-alphabetic? c)
                         (char-numeric? c)
                         (char=? c #\_))))
              (loop (add1 k))
              k))]
       [else #f])]))

(define (comment-start? line i)
  (or (zero? i)
      (let ([p (string-ref line (sub1 i))])
        (or (space-char? p)
            (memv p '(#\| #\& #\; #\< #\> #\( #\) #\[ #\] #\{ #\}))))))

;; Scan one line; returns (values shell-state' stack').
(define (scan-shell-line ln line state stack roles syntax word pairmap)
  (define n (string-length line))
  (define (content-depth stk) (sub1 (length stk)))
  (define (emit! i stk sr wr)
    (define depth (content-depth stk))
    (when (>= depth 0)
      (vector-set! (vector-ref roles ln) i (bracket-depth-role depth)))
    (when sr (vector-set! (vector-ref syntax ln) i sr))
    (when wr (vector-set! (vector-ref word ln) i wr)))
  (define (emit-range! a b stk sr wr)
    (define end (min b n))
    (define depth (content-depth stk))
    (define depth-role (and (>= depth 0) (bracket-depth-role depth)))
    (define rv (vector-ref roles ln))
    (define sv (and sr (vector-ref syntax ln)))
    (define wv (and wr (vector-ref word ln)))
    (for ([k (in-range a end)])
      (when depth-role (vector-set! rv k depth-role))
      (when sv (vector-set! sv k sr))
      (when wv (vector-set! wv k wr))))
  (define (emit-escape! i stk sr)
    (emit! i stk sr #f)
    (when (< (add1 i) n)
      (emit! (add1 i) stk sr #f))
    (min n (+ i 2)))
  (let loop ([i 0]
             [q (shell-state-quote-mode state)]
             [st stack])
    (cond
      [(>= i n)
       (values (shell-state q) st)]
      ;; single-quoted literal: no escapes, brackets/comments ignored.
      [(eq? q 'single)
       (define c (string-ref line i))
       (emit! i st 'syntax-string #f)
       (loop (add1 i) (if (char=? c #\') #f q) st)]
      ;; double-quoted literal: escapes + variables highlighted; brackets ignored.
      [(eq? q 'double)
       (define c (string-ref line i))
       (cond
         [(char=? c #\")
          (emit! i st 'syntax-string #f)
          (loop (add1 i) #f st)]
         [(char=? c #\\)
          (loop (emit-escape! i st 'syntax-string) q st)]
         [(char=? c #\$)
          (define e (dollar-end line i n))
          (cond
            [e (emit-range! i e st 'syntax-variable #f)
               (loop e q st)]
            [else (emit! i st 'syntax-string #f) (loop (add1 i) q st)])]
         [else
          (emit! i st 'syntax-string #f)
          (loop (add1 i) q st)])]
      ;; backtick command substitution: colored as string, tolerant of newlines.
      [(eq? q 'backtick)
       (define c (string-ref line i))
       (cond
         [(char=? c #\`)
          (emit! i st 'syntax-string #f)
          (loop (add1 i) #f st)]
         [(char=? c #\\)
          (loop (emit-escape! i st 'syntax-string) q st)]
         [else
          (emit! i st 'syntax-string #f)
          (loop (add1 i) q st)])]
      ;; normal shell code
      [else
       (define c (string-ref line i))
       (cond
         ;; comment at token boundary
         [(and (char=? c #\#) (comment-start? line i))
          (emit-range! i n st 'syntax-comment #f)
          (loop n q st)]
         ;; whitespace
         [(space-char? c)
          (emit! i st #f #f)
          (loop (add1 i) q st)]
         ;; quote openers
         [(char=? c #\')
          (emit! i st 'syntax-string #f)
          (loop (add1 i) 'single st)]
         [(char=? c #\")
          (emit! i st 'syntax-string #f)
          (loop (add1 i) 'double st)]
         [(char=? c #\`)
          (emit! i st 'syntax-string #f)
          (loop (add1 i) 'backtick st)]
         ;; unquoted backslash escape
         [(char=? c #\\)
          (loop (emit-escape! i st 'syntax-string) q st)]
         ;; variable reference
         [(char=? c #\$)
          (define e (dollar-end line i n))
          (cond
            [e (emit-range! i e st 'syntax-variable #f)
               (loop e q st)]
            [else (emit! i st 'syntax-operator #f)
                  (loop (add1 i) q st)])]
         ;; opening bracket
         [(open-bracket? c)
          (paint-bracket! roles ln i (length st))
          (loop (add1 i) q (cons (cons c (cons ln i)) st))]
         ;; closing bracket (strict stack match)
         [(close-bracket? c)
          (define top (and (pair? st) (car st)))
          (cond
            [(and top (matches? (car top) c))
             (define st* (cdr st))
             (paint-bracket! roles ln i (length st*))
             (define p1 (cdr top))
             (define p2 (cons ln i))
             (hash-set! pairmap p1 p2)
             (hash-set! pairmap p2 p1)
             (loop (add1 i) q st*)]
            [else
             (paint-bracket! roles ln i (length st))
             (loop (add1 i) q st)])]
         ;; bare word / number / keyword (checked before operator dispatch so
         ;; ordinary identifier characters avoid the operator scan)
         [(bare-word-char? c)
          (define end (scan-bare-end line i n))
          (define tok (substring line i end))
          (define num? (number-word? tok))
          (define sr (if num? 'syntax-number (shell-keyword-role tok)))
          (define wr (and (not num?) (word-color-role tok)))
          (emit-range! i end st sr wr)
          (loop end q st)]
         ;; shell operator / redirection / assignment
         [(shell-op-at line i n)
          => (λ (op)
               (define len (string-length op))
               (emit-range! i (+ i len) st 'syntax-operator #f)
               (loop (+ i len) q st))]
         ;; other single character (e.g. comma / punctuation)
         [else
          (emit! i st #f #f)
          (loop (add1 i) q st)])])))

(define (scan-shell-text text)
  (unless (string? text) (error 'scan-shell-text "expected string"))
  (define lines (string->lines text))
  (define roles
    (for/vector ([line (in-list lines)])
      (make-vector (string-length line) #f)))
  (define syntax
    (for/vector ([line (in-list lines)])
      (make-vector (string-length line) #f)))
  (define word
    (for/vector ([line (in-list lines)])
      (make-vector (string-length line) #f)))
  (define pairmap (make-hash))
  (define-values (final-state final-stack)
    (for/fold ([state (shell-state #f)] [stack '()])
              ([line (in-list lines)] [ln (in-naturals)])
      (define-values (state* stack*)
        (scan-shell-line ln line state stack roles syntax word pairmap))
      (values state* stack*)))
  (define complete?
    (and (null? final-stack) (not (shell-state-quote-mode final-state))))
  (shell-scan roles pairmap complete? '() syntax word))

(define (shell-role-at scan line col)
  (role-vector-at (shell-scan-roles scan) line col))
(define (shell-syntax-role-at scan line col)
  (role-vector-at (shell-scan-syntax-roles scan) line col))
(define (shell-word-role-at scan line col)
  (role-vector-at (shell-scan-word-roles scan) line col))

(define (shell-pair-at scan line col)
  (hash-ref (shell-scan-pairmap scan) (cons line col) #f))

(define (shell-match-positions scan cursor)
  (bracket-match-positions
   (λ (ln c) (shell-role-at scan ln c))
   (λ (ln c) (shell-pair-at scan ln c))
   cursor))

(define (shell-scan->role-lines scan)
  (shell-scan-roles scan))
(define (shell-scan->syntax-role-lines scan)
  (shell-scan-syntax-roles scan))
(define (shell-scan->word-role-lines scan)
  (shell-scan-word-roles scan))

(define (shell-scan->matched-role-lines scan cursor)
  (apply-match-roles (shell-scan-roles scan)
                     (λ (ln c) (shell-role-at scan ln c))
                     (shell-match-positions scan cursor)))
