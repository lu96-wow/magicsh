#lang racket

;;; rebuild/magicsh/editor/repl-scan.rkt - pure s-expression input scanner (mode, brackets, roles)
;;;
;;; Responsibility:
;;;   * detect text-derived input mode: first non-whitespace char '(' => 'repl
;;;   * scan complete text into per-character semantic role layers:
;;;       bracket roles: bracket-depth-N / -bracket / -match
;;;       syntax roles : syntax-comment / syntax-string / syntax-number /
;;;                      syntax-keyword-{def,control,macro,binding,module}
;;;       word roles   : word-color-N (djb2 hash of the identifier)
;;;     using strict stack matching of () [] {} (types must match)
;;;   * ignore brackets inside strings, line comments, nested #|...|# block
;;;     comments and character literals (#\( etc.)
;;;   * compute completeness for Enter/submit: delimiters balanced, no
;;;     unexpected close, lexical state closed (string/block-comment/bar-symbol)
;;;   * pair map (line . col) -> (line . col); cursor at bracket or immediately
;;;     after it highlights the matching pair
;;;
;;; Pure and independent from terminal/display.  Color theme is applied later
;;; via ui/syntax-theme.rkt (roles are language-level, faces are theme-level).

(require racket/list
         "model.rkt"
         "highlight/bracket-roles.rkt"
         "highlight/word-color.rkt"
         "highlight/racket-keywords.rkt"
         "highlight/scan-common.rkt"
         (only-in "model/text.rkt" string->lines string-normalize-newlines))

(provide
 (all-from-out "highlight/bracket-roles.rkt")
 (struct-out repl-scan)
 input-mode-of-text
 input-mode-of-document
 scan-repl-text
 repl-scan-complete?
 repl-scan-pair-map
 repl-role-at
 repl-syntax-role-at
 repl-word-role-at
 repl-pair-at
 repl-match-positions
 repl-scan->role-lines
 repl-scan->matched-role-lines
 repl-scan->syntax-role-lines
 repl-scan->word-role-lines
 cursor-at-document-end?)

(define keyword-roles
  (for/hash ([cat (in-list keyword-category-order)])
    (values cat (string->symbol (format "syntax-keyword-~a" cat)))))

(define (keyword-role word)
  (define cat (keyword-category word))
  (and cat (hash-ref keyword-roles cat #f)))

;; mode detection: first non-whitespace char is '('
(define (input-mode-of-text text)
  (unless (string? text) (error 'input-mode-of-text "expected string"))
  (let loop ([i 0] [n (string-length text)])
    (cond
      [(>= i n) 'shell]
      [(char-whitespace? (string-ref text i)) (loop (add1 i) n)]
      [(char=? (string-ref text i) #\() 'repl]
      [else 'shell])))

;; Same mode detection over an editor document without materializing the full
;; text string.  Newlines count as whitespace between document lines.
(define (input-mode-of-document doc)
  (define lines (document-lines-vec doc))
  (define nlines (vector-length lines))
  (let line-loop ([li 0])
    (cond
      [(>= li nlines) 'shell]
      [else
       (define line (vector-ref lines li))
       (define n (string-length line))
       (let char-loop ([i 0])
         (cond
           [(>= i n) (line-loop (add1 li))]
           [(char-whitespace? (string-ref line i)) (char-loop (add1 i))]
           [(char=? (string-ref line i) #\() 'repl]
           [else 'shell]))])))

(struct scan-state
  (stack        ; list of (cons open-char (cons line col))
   block-depth  ; nested #| |# depth
   in-string?   ; inside "..."
   in-bar?      ; inside |...| symbol
   errors)      ; list of (list kind line col char)
  #:transparent)

;; Field `completeness` avoids name clash with predicate repl-scan-complete?
(struct repl-scan
  (roles       ; bracket roles: line -> vector of role symbol | #f
   pairmap     ; hash: (line . col) -> (line . col)
   completeness
   errors      ; list
   syntax-roles ; syntax roles: line -> vector of role symbol | #f
   word-roles)  ; word-color roles: line -> vector of role symbol | #f
  #:transparent)

(define (repl-scan-complete? s) (repl-scan-completeness s))
(define (repl-scan-pair-map s) (repl-scan-pairmap s))

(define (paint-bracket! roles line i level)
  (when (>= level 0)
    (vector-set! (vector-ref roles line) i (bracket-bracket-role level))))

(define (delimiter? c)
  (or (char-whitespace? c)
      (memv c '(#\( #\) #\[ #\] #\{ #\}
                #\" #\; #\' #\` #\,))))

(define (symbol-char? c)
  (and (not (delimiter? c))
       (not (char=? c #\\))))

(define (scan-symbol-end text i n)
  (let next ([k (add1 i)])
    (cond
      [(>= k n) k]
      [(not (symbol-char? (string-ref text k))) k]
      ;; stop before a nested block comment / datum-comment marker
      [(and (char=? (string-ref text k) #\#)
            (< (add1 k) n)
            (or (char=? (string-ref text (add1 k)) #\|)
                (char=? (string-ref text (add1 k)) #\;)))
       k]
      [else (next (add1 k))])))

(define (scan-number-end text i n)
  (let next ([k (add1 i)])
    (if (and (< k n)
             (let ([c (string-ref text k)])
               (or (char-numeric? c) (char=? c #\.))))
        (next (add1 k))
        k)))

;; Scan one line; returns updated state.  Mutates role vectors and pairmap.
(define (scan-line! line text roles syntax word pairmap errors-box st)
  (define n (string-length text))
  (define stack (scan-state-stack st))
  (define block0 (scan-state-block-depth st))
  (define string0 (scan-state-in-string? st))
  (define bar0 (scan-state-in-bar? st))
  (define (content-depth stk)
    (sub1 (length stk)))
  (define (add-error! kind col ch)
    (set-box! errors-box
              (append (unbox errors-box) (list (list kind line col ch)))))
  (define (finish! stk block string? bar?)
    (scan-state stk block string? bar? (unbox errors-box)))
  ;; Paint a non-bracket character at the current bracket depth plus optional
  ;; syntax / word-color layers.
  (define (emit! i stk sr wr)
    (define depth (content-depth stk))
    (when (>= depth 0)
      (vector-set! (vector-ref roles line) i (bracket-depth-role depth)))
    (when sr (vector-set! (vector-ref syntax line) i sr))
    (when wr (vector-set! (vector-ref word line) i wr)))
  (define (emit-range! a b stk sr wr)
    (define end (min b n))
    (define depth (content-depth stk))
    (define depth-role (and (>= depth 0) (bracket-depth-role depth)))
    (define rv (vector-ref roles line))
    (define sv (and sr (vector-ref syntax line)))
    (define wv (and wr (vector-ref word line)))
    (for ([k (in-range a end)])
      (when depth-role (vector-set! rv k depth-role))
      (when sv (vector-set! sv k sr))
      (when wv (vector-set! wv k wr))))
  (let loop ([i 0] [stack stack] [block block0]
             [in-string? string0] [in-bar? bar0])
    (cond
      [(>= i n) (finish! stack block in-string? in-bar?)]
      [(> block 0)
       (define c (string-ref text i))
       (cond
         [(and (< (add1 i) n)
               (char=? c #\#)
               (char=? (string-ref text (add1 i)) #\|))
          (emit! i stack 'syntax-comment #f)
          (emit! (add1 i) stack 'syntax-comment #f)
          (loop (+ i 2) stack (add1 block) in-string? in-bar?)]
         [(and (< (add1 i) n)
               (char=? c #\|)
               (char=? (string-ref text (add1 i)) #\#))
          (emit! i stack 'syntax-comment #f)
          (emit! (add1 i) stack 'syntax-comment #f)
          (loop (+ i 2) stack (sub1 block) in-string? in-bar?)]
         [else
          (emit! i stack 'syntax-comment #f)
          (loop (add1 i) stack block in-string? in-bar?)])]
      [in-string?
       (define c (string-ref text i))
       (cond
         [(char=? c #\\)
          (emit! i stack 'syntax-string #f)
          (when (< (add1 i) n)
            (emit! (add1 i) stack 'syntax-string #f))
          (loop (min n (+ i 2)) stack block #t in-bar?)]
         [(char=? c #\")
          (emit! i stack 'syntax-string #f)
          (loop (add1 i) stack block #f in-bar?)]
         [else
          (emit! i stack 'syntax-string #f)
          (loop (add1 i) stack block #t in-bar?)])]
      [in-bar?
       (define c (string-ref text i))
       (cond
         [(char=? c #\\)
          (emit! i stack #f #f)
          (when (< (add1 i) n)
            (emit! (add1 i) stack #f #f))
          (loop (min n (+ i 2)) stack block in-string? #t)]
         [(char=? c #\|)
          (emit! i stack #f #f)
          (loop (add1 i) stack block in-string? #f)]
         [else
          (emit! i stack #f #f)
          (loop (add1 i) stack block in-string? #t)])]
      [else
       (define c (string-ref text i))
       (cond
         ;; line comment
         [(char=? c #\;)
          (emit-range! i n stack 'syntax-comment #f)
          (loop n stack block in-string? in-bar?)]
         ;; nested block comment start
         [(and (< (add1 i) n)
               (char=? c #\#)
               (char=? (string-ref text (add1 i)) #\|))
          (emit! i stack 'syntax-comment #f)
          (emit! (add1 i) stack 'syntax-comment #f)
          (loop (+ i 2) stack 1 in-string? in-bar?)]
         ;; character literal #\...
         [(and (< (add1 i) n)
               (char=? c #\#)
               (char=? (string-ref text (add1 i)) #\\))
          (define j (+ i 2))
          (emit! i stack 'syntax-string #f)
          (emit! (add1 i) stack 'syntax-string #f)
          (cond
            [(>= j n)
             (add-error! 'dangling-char i c)
             (loop n stack block in-string? in-bar?)]
            [(char-alphabetic? (string-ref text j))
             (define end
               (let next ([k j])
                 (if (and (< k n)
                          (let ([ck (string-ref text k)])
                            (or (char-alphabetic? ck) (char-numeric? ck))))
                     (next (add1 k))
                     k)))
             (emit-range! (+ i 2) end stack 'syntax-string #f)
             (loop end stack block in-string? in-bar?)]
            [else
             (define end (add1 j))
             (emit-range! (+ i 2) end stack 'syntax-string #f)
             (loop end stack block in-string? in-bar?)])]
         ;; string start
         [(char=? c #\")
          (emit! i stack 'syntax-string #f)
          (loop (add1 i) stack block #t in-bar?)]
         ;; |symbol| start
         [(char=? c #\|)
          (emit! i stack #f #f)
          (loop (add1 i) stack block in-string? #t)]
         ;; open bracket
         [(open-bracket? c)
          (paint-bracket! roles line i (length stack))
          (loop (add1 i) (cons (cons c (cons line i)) stack)
                block in-string? in-bar?)]
         ;; close bracket
         [(close-bracket? c)
          (define top (and (pair? stack) (car stack)))
          (cond
            [(and top (matches? (car top) c))
             (define stack* (cdr stack))
             (paint-bracket! roles line i (length stack*))
             (define p1 (cdr top))
             (define p2 (cons line i))
             (hash-set! pairmap p1 p2)
             (hash-set! pairmap p2 p1)
             (loop (add1 i) stack* block in-string? in-bar?)]
            [else
             ;; mismatch/unmatched close: do not pop; mark error; paint at
             ;; current stack depth like edit's bracket scanner.
             (add-error! 'unmatched-close i c)
             (paint-bracket! roles line i (length stack))
             (loop (add1 i) stack block in-string? in-bar?)])]
         ;; number literal
         [(char-numeric? c)
          (define end (scan-number-end text i n))
          (emit-range! i end stack 'syntax-number #f)
          (loop end stack block in-string? in-bar?)]
         ;; symbol / identifier
         [(symbol-char? c)
          (define end (scan-symbol-end text i n))
          (define token (substring text i end))
          (define sr (keyword-role token))
          (define wr (word-color-role token))
          (emit-range! i end stack sr wr)
          (loop end stack block in-string? in-bar?)]
         [else
          (emit! i stack #f #f)
          (loop (add1 i) stack block in-string? in-bar?)])])))

(define (scan-repl-text text)
  (unless (string? text) (error 'scan-repl-text "expected string"))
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
  (define errors-box (box '()))
  (define final-st
    (for/fold ([st (scan-state '() 0 #f #f '())])
              ([line (in-list lines)] [ln (in-naturals)])
      (scan-line! ln line roles syntax word pairmap errors-box st)))
  (define stack (scan-state-stack final-st))
  (define block (scan-state-block-depth final-st))
  (define in-string? (scan-state-in-string? final-st))
  (define in-bar? (scan-state-in-bar? final-st))
  (define errors (unbox errors-box))
  (define complete?
    (and (null? stack) (zero? block) (not in-string?) (not in-bar?)
         (null? errors)))
  (repl-scan roles pairmap complete? errors syntax word))

(define (repl-role-at scan line col)
  (role-vector-at (repl-scan-roles scan) line col))

(define (repl-syntax-role-at scan line col)
  (role-vector-at (repl-scan-syntax-roles scan) line col))

(define (repl-word-role-at scan line col)
  (role-vector-at (repl-scan-word-roles scan) line col))

(define (repl-pair-at scan line col)
  (hash-ref (repl-scan-pairmap scan) (cons line col) #f))

;; Find bracket at cursor (or immediately left of cursor) and return list of
;; the two matched positions, or '().
(define (repl-match-positions scan cursor)
  (bracket-match-positions
   (λ (ln c) (repl-role-at scan ln c))
   (λ (ln c) (repl-pair-at scan ln c))
   cursor))

(define (repl-scan->role-lines scan)
  (repl-scan-roles scan))

(define (repl-scan->syntax-role-lines scan)
  (repl-scan-syntax-roles scan))

(define (repl-scan->word-role-lines scan)
  (repl-scan-word-roles scan))

(define (repl-scan->matched-role-lines scan cursor)
  (apply-match-roles (repl-scan-roles scan)
                     (λ (ln c) (repl-role-at scan ln c))
                     (repl-match-positions scan cursor)))

;; cursor at document end? helper works on text + cursor point (line . col)
(define (cursor-at-document-end? text cursor)
  ;; newline-normalized document end is last line length
  (define lines (string->lines (string-normalize-newlines text)))
  (define last-line (sub1 (length lines)))
  (define last-col (string-length (list-ref lines last-line)))
  (and cursor (= (car cursor) last-line) (= (cdr cursor) last-col)))
