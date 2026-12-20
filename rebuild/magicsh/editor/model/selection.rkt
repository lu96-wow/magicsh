#lang racket

;;; rebuild/magicsh/editor/model/selection.rkt - editor selections and multi-cursor selection sets
;;;
;;; Responsibility: pure selection values, movement/extension, primary
;;; selection, dedupe and normalization.  No document mutation here.

(require racket/list
         "point.rkt")

(provide
 (struct-out selection) make-selection caret caret?
 selection-point selection-range selection-empty? selection=?
 selection<? selection-with-head selection-with-anchor
 selection-map-head selection-map-anchor selection-map-both
 selection-go selection-extend selection-normalize
 (struct-out selections) make-selections selections-of selections-one
 selections-count selections-primary selections-add selections-remove
 selections-set-primary selections-set-primary-value
 selections-map selections-map-primary
 selections-go selections-extend selections-go-primary
 selections-extend-primary selections-dedupe selections-normalize
 selections-clamp)

;; ── selections ────────────────────────────────────────────────────────

(struct selection (anchor head) #:transparent)

(define (make-selection anchor head) (selection anchor head))
(define (caret p) (selection p p))
(define (selection-empty? s) (point=? (selection-anchor s) (selection-head s)))
(define (caret? s) (selection-empty? s))
(define (selection-point s) (selection-head s))

(define (selection-range s)
  (define a (selection-anchor s))
  (define h (selection-head s))
  (if (point<=? a h)
      (values a h)
      (values h a)))

(define (selection=? a b)
  (and (point=? (selection-anchor a) (selection-anchor b))
       (point=? (selection-head a) (selection-head b))))

(define (selection<? a b)
  (define-values (as ae) (selection-range a))
  (define-values (bs be) (selection-range b))
  (cond
    [(point<? as bs) #t]
    [(point<? bs as) #f]
    [else (point<? ae be)]))

(define (selection-with-head s p) (make-selection (selection-anchor s) p))
(define (selection-with-anchor s p) (make-selection p (selection-head s)))
(define (selection-map-head f s) (selection-with-head s (f (selection-head s))))
(define (selection-map-anchor f s) (selection-with-anchor s (f (selection-anchor s))))
(define (selection-map-both f s)
  (make-selection (f (selection-anchor s)) (f (selection-head s))))
(define (selection-go s f) (caret (f (selection-head s))))
(define (selection-extend s f) (selection-map-head f s))
(define (selection-normalize s)
  (define-values (a h) (selection-range s))
  (make-selection a h))

(struct selections (items primary-index) #:transparent)

(define (make-selections items primary-index)
  (unless (pair? items)
    (error 'make-selections "at least one selection required"))
  (selections items (max 0 (min primary-index (sub1 (length items))))))

(define (selections-of items [primary-index 0])
  (make-selections items primary-index))

(define (selections-one s) (make-selections (list s) 0))
(define (selections-count ss) (length (selections-items ss)))
(define (selections-primary ss)
  (list-ref (selections-items ss) (selections-primary-index ss)))

(define (index-of-selection items x)
  (for/first ([s (in-list items)] [i (in-naturals)]
              #:when (selection=? s x))
    i))

(define (selections-add ss new-items)
  (make-selections (append (selections-items ss) new-items)
                   (selections-primary-index ss)))

(define (selections-remove ss drops)
  (define old (selections-items ss))
  (define primary (selections-primary ss))
  (define kept (filter (λ (s) (not (ormap (λ (d) (selection=? s d)) drops))) old))
  (if (null? kept)
      ss
      (make-selections kept (or (index-of-selection kept primary) 0))))

(define (selections-set-primary ss i)
  (make-selections (selections-items ss)
                   (max 0 (min i (sub1 (length (selections-items ss)))))))

(define (selections-set-primary-value ss s)
  (define idx (index-of-selection (selections-items ss) s))
  (if idx (make-selections (selections-items ss) idx) ss))

(define (selections-map ss f)
  (make-selections (map f (selections-items ss)) (selections-primary-index ss)))

(define (selections-map-primary ss f)
  (define i (selections-primary-index ss))
  (define items (selections-items ss))
  (make-selections
   (for/list ([x (in-list items)] [j (in-naturals)])
     (if (= j i) (f x) x))
   i))

(define (selections-dedupe ss)
  (define kept (remove-duplicates (selections-items ss)
                                  (λ (a b) (selection=? a b))))
  (define primary (selections-primary ss))
  (make-selections kept (or (index-of-selection kept primary) 0)))

(define (selections-go ss f)
  (selections-dedupe (selections-map ss (λ (s) (selection-go s f)))))

(define (selections-extend ss f)
  (selections-map ss (λ (s) (selection-extend s f))))

(define (selections-go-primary ss f)
  (selections-map-primary ss (λ (s) (selection-go s f))))
(define (selections-extend-primary ss f)
  (selections-map-primary ss (λ (s) (selection-extend s f))))

(define (selections-clamp ss line-count line-length)
  (selections-map ss
    (λ (s)
      (make-selection
       (point-clamp (selection-anchor s) line-count line-length)
       (point-clamp (selection-head s) line-count line-length)))))

(define (primary-index-of items target)
  (define-values (a b) (selection-range target))
  (define (full-contains? x)
    (define-values (xa xb) (selection-range x))
    (and (point<=? xa a) (point<=? b xb)))
  (define (half-open-contains? x p)
    (define-values (xa xb) (selection-range x))
    (and (point<=? xa p) (point<? p xb)))
  (define (closed-contains? x p)
    (define-values (xa xb) (selection-range x))
    (and (point<=? xa p) (point<=? p xb)))
  (or
   (for/first ([x (in-list items)] [i (in-naturals)]
               #:when (if (point=? a b)
                          (or (selection=? x target)
                              (half-open-contains? x a)
                              (closed-contains? x a))
                          (full-contains? x)))
     i)
   0))

(define (selections-normalize ss)
  (define raw-items (selections-items ss))
  (cond
    [(and (pair? raw-items) (null? (cdr raw-items)))
     (if (= (selections-primary-index ss) 0)
         ss
         (make-selections raw-items 0))]
    [else
     (define target (selections-primary ss))
     (define items-in (sort (selections-items (selections-dedupe ss)) selection<?))
     (define merged
       (for/fold ([acc '()]) ([s (in-list items-in)])
         (cond
           [(null? acc) (list s)]
           [else
            (define prev (car acc))
            (define-values (ps pe) (selection-range prev))
            (define-values (cs ce) (selection-range s))
            (if (point<? cs pe)
                (cons (make-selection ps (if (point<? pe ce) ce pe)) (cdr acc))
                (cons s acc))])))
     (define items (reverse merged))
     (make-selections items (primary-index-of items target))]))

