#lang racket

;;; magicsh - pure syntax-aware newline indentation
;;;
;;; Follows edit-tui's original Racket indent rules (bracket stack, with
;;; strings/comments/char literals filtered by our syntax scanners):
;;;
;;; Racket/s-exp:
;;;   * prefix opens a new bracket      -> current leading indent + 2
;;;   * still inside an open bracket    -> innermost open column + 2
;;;   * otherwise                       -> 0
;;;
;;; Shell:
;;;   * same bracket-stack rules for () [] {} outside quotes/comments
;;;   * otherwise keep the current line's leading whitespace (string / quote
;;;     continuation lines stay aligned)

(require racket/string
         "syntax/bracket-roles.rkt"
         "sexp-scan.rkt"
         "shell-scan.rkt"
         "model/text.rkt")

(provide leading-whitespace
         indent-for-newline
         racket-indent-for-newline
         shell-indent-for-newline)

(define (leading-whitespace s)
  (unless (string? s) (error 'leading-whitespace "expected string"))
  (let loop ([i 0])
    (if (and (< i (string-length s))
             (let ([c (string-ref s i)])
               (or (char=? c #\space) (char=? c #\tab))))
        (loop (add1 i))
        (substring s 0 i))))

;; Number of leading whitespace characters in line[0..col) (same as old
;; edit-tui racket-indent leading-space-count on the prefix before the caret).
(define (prefix-leading-count line col)
  (let loop ([i 0] [limit (min col (string-length line))])
    (if (and (< i limit) (char-whitespace? (string-ref line i)))
        (loop (add1 i) limit)
        i)))

(define (bracket-role-at role-line col)
  (and role-line
       (>= col 0)
       (< col (vector-length role-line))
       (vector-ref role-line col)))

;; Scan chars [from, to) of one line, updating stack of (open-char . column).
;; Bracket chars are identified by scanner roles, so strings/comments/char
;; literals/quoted shell text are already excluded.
(define (scan-bracket-stack line role-line from to stack)
  (define limit (min to (string-length line)))
  (for/fold ([st stack]) ([i (in-range (max 0 from) (max 0 limit))])
    (define role (bracket-role-at role-line i))
    (if (bracket-char-role? role)
        (let ([ch (string-ref line i)])
          (cond
            [(open-bracket? ch) (cons (cons ch i) st)]
            [(close-bracket? ch)
             (if (and (pair? st) (matches? (car (car st)) ch))
                 (cdr st)
                 st)]
            [else st]))
        st)))

;; lines / bracket-role-lines / target line / caret column.
;; Returns indentation spaces, or #f when not in a bracket context (caller can
;; choose whether to fall back to the line's leading whitespace).
(define (bracket-indent-prefix lines role-lines line col)
  (define n (length lines))
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (< line 0)
         (>= line n))
     #f]
    [else
     (define role-lines-v (if (vector? role-lines) role-lines (list->vector role-lines)))
     (define start-stack
       (for/fold ([st '()]) ([ln (in-range 0 line)])
         (define line-text (list-ref lines ln))
         (define role-line (and (< ln (vector-length role-lines-v))
                                (vector-ref role-lines-v ln)))
         (scan-bracket-stack line-text role-line 0 (string-length line-text) st)))
     (define line-text (list-ref lines line))
     (define role-line (and (< line (vector-length role-lines-v))
                            (vector-ref role-lines-v line)))
     (define prefix-len (min col (string-length line-text)))
     (define leading (prefix-leading-count line-text prefix-len))
     (define after
       (scan-bracket-stack line-text role-line 0 prefix-len start-stack))
     (define indent
       (cond
         ;; the prefix itself opened one or more new brackets: indent one level
         [(> (length after) (length start-stack)) (+ leading 2)]
         ;; still inside a bracket: align after the innermost opener
         [(pair? after) (+ (cdr (car after)) 2)]
         [else #f]))
     (and indent (make-string (max 0 indent) #\space))]))

(define (racket-indent-for-newline text line col)
  (define lines (string->lines text))
  (define roles (sexp-scan-roles (scan-sexp-text text)))
  (or (bracket-indent-prefix lines roles line col) ""))

(define (prefix-leading-whitespace line col)
  (define count (prefix-leading-count line col))
  (substring line 0 count))

(define (shell-indent-for-newline text line col)
  (define lines (string->lines text))
  (define roles (shell-scan-roles (scan-shell-text text)))
  (or (bracket-indent-prefix lines roles line col)
      (if (and (exact-nonnegative-integer? line)
               (< line (length lines)))
          (prefix-leading-whitespace (list-ref lines line) col)
          "")))

;; mode = 'sexp / 'racket | 'shell | anything else -> leading whitespace copy.
;; The 3-argument form is kept for simple callers/tests; editor commands pass
;; the active input mode explicitly.
(define (indent-for-newline text line col [mode 'leading])
  (case mode
    [(sexp racket) (racket-indent-for-newline text line col)]
    [(shell) (shell-indent-for-newline text line col)]
    [else
     (define lines (string->lines text))
     (if (and (exact-nonnegative-integer? line)
              (>= line 0)
              (< line (length lines)))
         (prefix-leading-whitespace (list-ref lines line) col)
         "")]))
