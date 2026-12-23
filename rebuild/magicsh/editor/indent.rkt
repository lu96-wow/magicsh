#lang racket

;;; rebuild/magicsh/editor/indent.rkt - pure syntax-aware newline indentation
;;;
;;; Both shell and s-expression modes align continuation lines to the
;;; previous line's first character position by copying its leading
;;; whitespace verbatim.  No bracket-stack / fixed +2 indentation is added.

(require racket/string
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

;; Newline indentation aligns the new line with the first-character position
;; of the previous line: copy that line's leading whitespace verbatim instead
;; of adding a fixed two-space level.
(define (line-leading-indent text line)
  (define lines (string->lines text))
  (if (and (exact-nonnegative-integer? line)
           (>= line 0)
           (< line (length lines)))
      (leading-whitespace (list-ref lines line))
      ""))

(define (racket-indent-for-newline text line _col)
  (line-leading-indent text line))

(define (prefix-leading-whitespace line col)
  (define count (prefix-leading-count line col))
  (substring line 0 count))

(define (shell-indent-for-newline text line _col)
  (line-leading-indent text line))

;; mode = 'repl / 'racket | 'shell | anything else -> leading whitespace copy.
;; The 3-argument form is kept for simple callers/tests; editor commands pass
;; the active input mode explicitly.
(define (indent-for-newline text line col [mode 'leading])
  (case mode
    [(repl racket) (racket-indent-for-newline text line col)]
    [(shell) (shell-indent-for-newline text line col)]
    [else
     (define lines (string->lines text))
     (if (and (exact-nonnegative-integer? line)
              (>= line 0)
              (< line (length lines)))
         (prefix-leading-whitespace (list-ref lines line) col)
         "")]))
