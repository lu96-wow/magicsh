#lang racket

;;; rebuild/magicsh/editor/model/point.rkt - document point coordinates
;;;
;;; Responsibility: immutable (line, column) points, ordering, and clamping.

(provide
 (struct-out point) make-point
 point<? point=? point<=? point-clamp)

(struct point (line column) #:transparent)

(define (make-point line column)
  (unless (and (exact-nonnegative-integer? line)
               (exact-nonnegative-integer? column))
    (error 'make-point "expected nonnegative integers: ~a ~a" line column))
  (point line column))

(define (point<? a b)
  (or (< (point-line a) (point-line b))
      (and (= (point-line a) (point-line b))
           (< (point-column a) (point-column b)))))
(define (point=? a b)
  (and (= (point-line a) (point-line b))
       (= (point-column a) (point-column b))))
(define (point<=? a b) (or (point<? a b) (point=? a b)))

(define (point-clamp p line-count line-length)
  (define l (max 0 (min (point-line p) (sub1 line-count))))
  (define c (max 0 (min (point-column p) (line-length l))))
  (make-point l c))
