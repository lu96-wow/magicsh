#lang racket

;;; magicsh - pure s-expression input scanner (mode, brackets, depth, pairs)
;;;
;;; Responsibility:
;;;   * detect text-derived input mode: first non-whitespace char '(' => 'sexp
;;;   * scan complete text into per-character semantic roles:
;;;       bracket-depth-N           content background inside depth N
;;;       bracket-depth-N-bracket   bracket glyph at depth N
;;;       bracket-depth-N-match     matched pair highlighted by cursor
;;;     using strict stack matching of () [] {} (types must match)
;;;   * ignore brackets inside strings, line comments, nested #|...|# block
;;;     comments and character literals (#\( etc.)
;;;   * compute completeness for Enter/submit: delimiters balanced, no
;;;     unexpected close, lexical state closed (string/block-comment/bar-symbol)
;;;   * pair map (line . col) -> (line . col); cursor at bracket or immediately
;;;     after it highlights the matching pair
;;;
;;; Pure and independent from terminal/display.  Color theme is applied later.

(require racket/list
         racket/string)

(provide
 sexp-bracket-color-count
 bracket-depth-role
 bracket-bracket-role
 bracket-match-role-of
 bracket-char-role?
 bracket-glyph-bg-role
 (struct-out sexp-scan)
 input-mode-of-text
 scan-sexp-text
 sexp-scan-complete?
 sexp-scan-pair-map
 sexp-role-at
 sexp-pair-at
 sexp-match-positions
 sexp-scan->role-lines
 sexp-scan->matched-role-lines
 cursor-at-document-end?)

(define sexp-bracket-color-count 8)

(define depth-role-table
  (for/vector ([i (in-range sexp-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a" i))))
(define bracket-role-table
  (for/vector ([i (in-range sexp-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-bracket" i))))
(define match-role-table
  (for/vector ([i (in-range sexp-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-match" i))))

(define bracket-role->match-table
  (for/hash ([i (in-range sexp-bracket-color-count)])
    (values (vector-ref bracket-role-table i)
            (vector-ref match-role-table i))))
(define glyph-bg-role-table
  (for*/hash ([i (in-range sexp-bracket-color-count)]
              [r (in-list (list (vector-ref bracket-role-table i)
                                (vector-ref match-role-table i)))])
    (values r (vector-ref depth-role-table i))))

(define (depth-index level) (modulo (max 0 level) sexp-bracket-color-count))
(define (bracket-depth-role level) (vector-ref depth-role-table (depth-index level)))
(define (bracket-bracket-role level) (vector-ref bracket-role-table (depth-index level)))
(define (bracket-match-role-of role) (and role (hash-ref bracket-role->match-table role #f)))
(define (bracket-char-role? role) (and role (hash-ref bracket-role->match-table role #f) #t))
(define (bracket-glyph-bg-role role) (and role (hash-ref glyph-bg-role-table role #f)))

(define (open-bracket? ch) (and (char? ch) (memv ch '(#\( #\[ #\{)) #t))
(define (close-bracket? ch) (and (char? ch) (memv ch '(#\) #\] #\})) #t))
(define (matching-close open)
  (case open [(#\() #\)] [(#\[) #\]] [(#\{) #\}] [else #f]))
(define (matches? open close) (eqv? (matching-close open) close))

;; mode detection: first non-whitespace char is '('
(define (input-mode-of-text text)
  (unless (string? text) (error 'input-mode-of-text "expected string"))
  (let loop ([i 0] [n (string-length text)])
    (cond
      [(>= i n) 'shell]
      [(char-whitespace? (string-ref text i)) (loop (add1 i) n)]
      [(char=? (string-ref text i) #\() 'sexp]
      [else 'shell])))

(define (string-normalize-newlines s)
  (regexp-replace* #rx"\r\n?" s "\n"))

(define (string->lines s)
  (define parts (string-split s "\n" #:trim? #f))
  (if (null? parts) (list "") parts))

(struct scan-state
  (stack        ; list of (cons open-char (cons line col))
   block-depth  ; nested #| |# depth
   in-string?   ; inside "..."
   in-bar?      ; inside |...| symbol
   errors)      ; list of (list kind line col char)
  #:transparent)

;; Field `completeness` avoids name clash with predicate sexp-scan-complete?
(struct sexp-scan
  (roles       ; vector: line -> vector of role symbol | #f
   pairmap     ; hash: (line . col) -> (line . col)
   completeness
   errors)     ; list
  #:transparent)

(define (sexp-scan-complete? s) (sexp-scan-completeness s))
(define (sexp-scan-pair-map s) (sexp-scan-pairmap s))

(define (paint-content! roles line i depth)
  (when (>= depth 0)
    (vector-set! (vector-ref roles line) i (bracket-depth-role depth))))

(define (paint-bracket! roles line i depth)
  (when (>= depth 0)
    (vector-set! (vector-ref roles line) i (bracket-bracket-role depth))))

;; Scan one line; returns updated state.  Mutates roles[line] and pairmap.
(define (scan-line! line text roles pairmap errors-box st)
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
          (paint-content! roles line i (content-depth stack))
          (paint-content! roles line (add1 i) (content-depth stack))
          (loop (+ i 2) stack (add1 block) in-string? in-bar?)]
         [(and (< (add1 i) n)
               (char=? c #\|)
               (char=? (string-ref text (add1 i)) #\#))
          (paint-content! roles line i (content-depth stack))
          (paint-content! roles line (add1 i) (content-depth stack))
          (loop (+ i 2) stack (sub1 block) in-string? in-bar?)]
         [else
          (paint-content! roles line i (content-depth stack))
          (loop (add1 i) stack block in-string? in-bar?)])]
      [in-string?
       (define c (string-ref text i))
       (paint-content! roles line i (content-depth stack))
       (cond
         [(char=? c #\\)
          (when (< (add1 i) n)
            (paint-content! roles line (add1 i) (content-depth stack)))
          (loop (min n (+ i 2)) stack block #t in-bar?)]
         [(char=? c #\")
          (loop (add1 i) stack block #f in-bar?)]
         [else (loop (add1 i) stack block #t in-bar?)])]
      [in-bar?
       (define c (string-ref text i))
       (paint-content! roles line i (content-depth stack))
       (cond
         [(char=? c #\\)
          (when (< (add1 i) n)
            (paint-content! roles line (add1 i) (content-depth stack)))
          (loop (min n (+ i 2)) stack block in-string? #t)]
         [(char=? c #\|) (loop (add1 i) stack block in-string? #f)]
         [else (loop (add1 i) stack block in-string? #t)])]
      [else
       (define c (string-ref text i))
       (cond
         ;; line comment
         [(char=? c #\;)
          (for ([j (in-range i n)])
            (paint-content! roles line j (content-depth stack)))
          (loop n stack block in-string? in-bar?)]
         ;; nested block comment start
         [(and (< (add1 i) n)
               (char=? c #\#)
               (char=? (string-ref text (add1 i)) #\|))
          (paint-content! roles line i (content-depth stack))
          (paint-content! roles line (add1 i) (content-depth stack))
          (loop (+ i 2) stack 1 in-string? in-bar?)]
         ;; character literal #\...
         [(and (< (add1 i) n)
               (char=? c #\#)
               (char=? (string-ref text (add1 i)) #\\))
          (paint-content! roles line i (content-depth stack))
          (paint-content! roles line (add1 i) (content-depth stack))
          (define j (+ i 2))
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
             (for ([k (in-range i end)])
               (paint-content! roles line k (content-depth stack)))
             (loop end stack block in-string? in-bar?)]
            [else
             (define end (add1 j))
             (for ([k (in-range i end)])
               (paint-content! roles line k (content-depth stack)))
             (loop end stack block in-string? in-bar?)])]
         ;; string start
         [(char=? c #\")
          (paint-content! roles line i (content-depth stack))
          (loop (add1 i) stack block #t in-bar?)]
         ;; |symbol| start
         [(char=? c #\|)
          (paint-content! roles line i (content-depth stack))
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
         [else
          (paint-content! roles line i (content-depth stack))
          (loop (add1 i) stack block in-string? in-bar?)])])))

(define (scan-sexp-text text)
  (unless (string? text) (error 'scan-sexp-text "expected string"))
  (define lines (string->lines text))
  (define roles
    (for/vector ([line (in-list lines)])
      (make-vector (string-length line) #f)))
  (define pairmap (make-hash))
  (define errors-box (box '()))
  (define final-st
    (for/fold ([st (scan-state '() 0 #f #f '())])
              ([line (in-list lines)] [ln (in-naturals)])
      (scan-line! ln line roles pairmap errors-box st)))
  (define stack (scan-state-stack final-st))
  (define block (scan-state-block-depth final-st))
  (define in-string? (scan-state-in-string? final-st))
  (define in-bar? (scan-state-in-bar? final-st))
  (define errors (unbox errors-box))
  (define complete?
    (and (null? stack) (zero? block) (not in-string?) (not in-bar?)
         (null? errors)))
  (sexp-scan roles pairmap complete? errors))

(define (sexp-role-at scan line col)
  (define roles (sexp-scan-roles scan))
  (and (>= line 0) (< line (vector-length roles))
       (let ([rv (vector-ref roles line)])
         (and (>= col 0) (< col (vector-length rv))
              (vector-ref rv col)))))

(define (sexp-pair-at scan line col)
  (hash-ref (sexp-scan-pairmap scan) (cons line col) #f))

;; Find bracket at cursor (or immediately left of cursor) and return list of
;; the two matched positions, or '().
(define (sexp-match-positions scan cursor)
  (cond
    [(not cursor) '()]
    [else
     (define line (car cursor))
     (define col (cdr cursor))
     (define (try c)
       (and (>= c 0)
            (let ([role (sexp-role-at scan line c)])
              (and (bracket-char-role? role)
                   (let ([other (sexp-pair-at scan line c)])
                     (and other (list (cons line c) other)))))))
     (or (try col) (try (sub1 col)) '())]))

(define (sexp-scan->role-lines scan)
  (sexp-scan-roles scan))

(define (sexp-scan->matched-role-lines scan cursor)
  (define base (sexp-scan-roles scan))
  (define matches (sexp-match-positions scan cursor))
  (if (null? matches)
      base
      (let ([lines (for/vector ([rv (in-vector base)]) (vector-copy rv))])
        (for ([pos (in-list matches)])
          (define ln (car pos))
          (define col (cdr pos))
          (define role (sexp-role-at scan ln col))
          (define match-role (bracket-match-role-of role))
          (when match-role
            (vector-set! (vector-ref lines ln) col match-role)))
        lines)))

;; cursor at document end? helper works on text + cursor point (line . col)
(define (cursor-at-document-end? text cursor)
  ;; newline-normalized document end is last line length
  (define lines (string->lines (string-normalize-newlines text)))
  (define last-line (sub1 (length lines)))
  (define last-col (string-length (list-ref lines last-line)))
  (and cursor (= (car cursor) last-line) (= (cdr cursor) last-col)))
