#lang racket

;;; rebuild/magicsh/editor/highlight/word-color.rkt - stable same-word coloring roles (pure)
;;;
;;; Each identifier maps to word-color-N by a deterministic djb2 hash of the
;;; word text: same word -> same color across lines, sessions, and buffers.
;;; Like edit-tui's lang/racket/color/word-color.rkt, this only produces a
;;; semantic role; the theme decides the actual foreground.

(provide
 word-color-count
 word-color-index
 word-color-role
 word-role?)

(define word-color-count 12)

(define (word-hash w)
  (for/fold ([h 5381]) ([c (in-string w)])
    (bitwise-and (+ (* h 33) (char->integer c)) #xFFFFFFFF)))

(define (word-color-index word)
  (modulo (word-hash word) (max 1 word-color-count)))

(define word-color-roles
  (for/vector ([i (in-range word-color-count)])
    (string->symbol (format "word-color-~a" i))))

(define (word-color-role word)
  (vector-ref word-color-roles (word-color-index word)))

(define (word-role? role)
  (and role
       (let ([s (symbol->string role)])
         (and (string-prefix? s "word-color-") #t))))
