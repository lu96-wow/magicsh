#lang racket

;;; rebuild/magicsh/ui/op.rkt - semantic terminal operation IR
;;;
;;; Responsibility: describe terminal effects as plain immutable data so that
;;; layout/view code is pure and serialization happens only at the outer sink.
;;; Coordinates are 0-based (rows and columns); scroll regions are inclusive.
;;; Op sequences are plain lists of op structs and compose with ops-append.

(provide
 (struct-out op)
 make-op op?
 op-seq?
 ops-append
 op-text op-styled-text op-newline op-move op-clear-eol op-clear-line
 op-scroll-region op-scroll-region-reset op-scroll-up op-scroll-down
 op-cursor-show op-cursor-hide op-style-reset op-save op-restore)

(struct op (kind args) #:transparent)

(define (make-op kind . args)
  (op kind args))

(define (op-seq? x)
  (and (list? x) (andmap op? x)))

(define (ops-append . seqs)
  (append* seqs))

(define (op-text s)
  (unless (string? s) (error 'op-text "expected string"))
  (op 'text (list s)))

;; face is an opaque semantic face value (see ui/styled.rkt); the sink
;; resolves it to SGR parameters at serialization time.
(define (op-styled-text s face)
  (unless (string? s) (error 'op-styled-text "expected string"))
  (op 'styled-text (list s face)))

(define (op-newline) (op 'newline '()))
(define (op-move row col) (op 'move (list row col)))
(define (op-clear-eol) (op 'clear-eol '()))
(define (op-clear-line) (op 'clear-line '()))
(define (op-scroll-region top bottom) (op 'scroll-region (list top bottom)))
(define (op-scroll-region-reset) (op 'scroll-region-reset '()))
(define (op-scroll-up n) (op 'scroll-up (list n)))
(define (op-scroll-down n) (op 'scroll-down (list n)))
(define (op-cursor-show) (op 'cursor-show '()))
(define (op-cursor-hide) (op 'cursor-hide '()))
(define (op-style-reset) (op 'style-reset '()))
(define (op-save) (op 'save '()))
(define (op-restore) (op 'restore '()))
