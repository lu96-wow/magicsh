#lang racket

;;; Unit tests for the immutable text/document/selection model.

(require rackunit
         "../../magicsh/editor/model.rkt")

(define (pt l c) (make-point l c))
(define (p->l p) (list (point-line p) (point-column p)))
(define (r->l r) (list (p->l (range-start r)) (p->l (range-end r))))
(define (sel->l s) (list (p->l (selection-anchor s)) (p->l (selection-head s))))

(test-case "line helpers"
  (check-equal? (string-normalize-newlines "a\r\nb\rc\n") "a\nb\nc\n")
  (check-equal? (string->lines "") '(""))
  (check-equal? (string->lines "a\n") '("a" ""))
  (check-equal? (string->lines "a\r\nb") '("a" "b"))
  (check-equal? (lines->string '("a" "b")) "a\nb"))

(test-case "document edits"
  (define d0 (document-open "hello\nworld"))
  (check-equal? (document->string d0) "hello\nworld")
  (check-equal? (document-line-count d0) 2)
  (check-equal? (document-line-length d0 1) 5)
  (let-values ([(d1 ch) (document-insert d0 0 5 "!")])
    (check-equal? (document->string d1) "hello!\nworld")
    (check-equal? (document-revision d1) 1)
    (check-equal? (document->string d0) "hello\nworld")
    (check-equal? (change-kind ch) 'insert)
    (check-equal? (document-change-text d1 ch) "!")
    (check-equal? (r->l (change-after ch)) '((0 5) (0 6))))
  (let-values ([(d1 ch) (document-delete d0 0 3 1 2)])
    (check-equal? (document->string d1) "helrld")
    (check-equal? (change-kind ch) 'delete))
  (let-values ([(d1 ch) (document-replace d0 0 2 1 3 "X\nY")])
    (check-equal? (document->string d1) "heX\nYld")
    (check-equal? (r->l (change-before ch)) '((0 2) (1 3)))
    (check-equal? (r->l (change-after ch)) '((0 2) (1 1))))
  (let-values ([(d1 ch) (document-insert (document-open "a中文b") 0 2 "X")])
    (check-equal? (document->string d1) "a中X文b")
    (check-equal? (r->l (change-after ch)) '((0 2) (0 3)))))

(test-case "point / range / change"
  (let ((d (document-open "abc\ndef")))
    (check-equal? (p->l (point-right d (pt 0 3))) '(1 0))
    (check-equal? (p->l (point-left d (pt 1 0))) '(0 3))
    (check-equal? (range-text d (make-range (pt 0 1) (pt 1 2))) "bc\nde")
    (check-equal? (p->l (point-word-left d (pt 0 3))) '(0 0))
    (check-equal? (p->l (point-word-right d (pt 1 0))) '(1 3)))
  (let* ((ch (make-change (make-range (pt 0 1) (pt 0 1))
                          (make-range (pt 0 1) (pt 0 3)))))
    (check-equal? (change-kind ch) 'insert)
    (check-equal? (p->l (changes-map-point (list ch) (pt 0 1))) '(0 3))
    (check-equal? (p->l (changes-map-point-literal (list ch) (pt 0 1))) '(0 1))
    (check-equal? (p->l (changes-map-point (list ch) (pt 0 2))) '(0 4)))
  (let* ((ch (make-change (make-range (pt 0 1) (pt 0 3))
                          (make-range (pt 0 1) (pt 0 1)))))
    (check-equal? (change-kind ch) 'delete)
    (check-false (change-map-point ch (pt 0 2)))
    (check-equal? (p->l (changes-map-point (list ch) (pt 0 2))) '(0 1))
    (check-equal? (p->l (changes-map-point (list ch) (pt 0 4))) '(0 2))))

(test-case "selections"
  (let* ((s1 (caret (pt 0 0)))
         (s2 (make-selection (pt 0 1) (pt 0 3)))
         (s3 (caret (pt 0 2)))
         (ss (selections-of (list s1 s2 s3) 1)))
    (check-equal? (selections-count ss) 3)
    (check-equal? (sel->l (selections-primary ss)) '((0 1) (0 3)))
    (check-equal? (sel->l (selection-normalize (make-selection (pt 0 3) (pt 0 1))))
                  '((0 1) (0 3)))
    (let* ((a (make-selection (pt 0 0) (pt 0 3)))
           (b (make-selection (pt 0 2) (pt 0 5)))
           (c (caret (pt 0 10)))
           (m (selections-normalize (selections-of (list a b c) 1))))
      (check-equal? (map sel->l (selections-items m))
                    '(((0 0) (0 5)) ((0 10) (0 10))))
      (check-equal? (sel->l (selections-primary m)) '((0 0) (0 5))))
    (let ((dup (selections-of (list (caret (pt 0 0)) s2 (caret (pt 0 0))) 0)))
      (check-equal? (selections-count
                     (selections-go dup (λ (q) (pt 0 0))))
                    1))))

(test-case "visual columns"
  (check-equal? (string-display-width "a中b") 4)
  (check-equal? (point-display-col (document-open "a中b") (pt 0 2)) 3)
  (check-equal? (display-col->char-col "a中b" 2) 1)
  (check-equal? (display-col->char-col "a中b" 3) 2)
  (check-equal? (display-col->char-col "a中b" 99) 3))
