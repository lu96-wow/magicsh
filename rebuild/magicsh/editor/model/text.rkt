#lang racket

;;; rebuild/magicsh/editor/model/text.rkt - editor text and display-width helpers
;;;
;;; Responsibility: newline normalization, string/logical-line conversion,
;;; and character-column <-> display-column conversion helpers.

(require racket/list
         racket/string
         (only-in tui/base-char/screen/width char-width string-width))

(provide
 string-normalize-newlines string->lines lines->string
 string-display-width string-range-display-width
 display-col->char-col)

(define (string-normalize-newlines s)
  (regexp-replace* #rx"\r\n?" s "\n"))

(define (string->lines s)
  (define norm (string-normalize-newlines s))
  (define parts (string-split norm "\n" #:trim? #f))
  (if (null? parts) (list "") parts))

(define (lines->string ls)
  (string-join ls "\n"))


(define (string-display-width s) (string-width s))

(define (string-range-display-width s start end)
  (for/sum ([i (in-range start end)])
    (char-width (string-ref s i))))

(define (display-col->char-col line target-col)
  (define n (string-length line))
  (let loop ([i 0] [w 0])
    (cond
      [(>= i n) n]
      [(>= w target-col) i]
      [(> (+ w (char-width (string-ref line i))) target-col) i]
      [else (loop (add1 i) (+ w (char-width (string-ref line i))))])))
