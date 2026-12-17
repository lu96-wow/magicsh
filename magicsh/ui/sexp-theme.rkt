#lang racket

;;; magicsh - semantic bracket theme for s-expression input mode
;;;
;;; Roles come from editor/sexp-scan.rkt (no ANSI):
;;;   bracket-depth-N           content background
;;;   bracket-depth-N-bracket   bracket glyph: brighter fg, same bg
;;;   bracket-depth-N-match     cursor pair: brightest fg + bold
;;;
;;; Default palette follows edit-tui's low-saturation 8-depth bracket theme.

(require racket/list
         "../editor/sexp-scan.rkt"
         "styled.rkt")

(provide
 sexp-role->face
 sexp-scan->face-lines)

(define (rgb-lighten c amount)
  (define (lift v)
    (inexact->exact
     (round (max 0 (min 255 (+ v (* (- 255 v) amount)))))))
  (rgb (lift (rgb-r c)) (lift (rgb-g c)) (lift (rgb-b c))))

(define bracket-base-colors
  '((36 40 58) (28 47 49) (48 46 30) (30 49 40)
    (42 34 58) (34 44 58) (38 48 34) (44 38 54)))

(define role->face-table
  (let ([h (make-hash)])
    (for ([i (in-range sexp-bracket-color-count)]
          [base (in-list bracket-base-colors)])
      (define bg (apply rgb base))
      (hash-set! h (bracket-depth-role i) (face #f bg '()))
      (hash-set! h (bracket-bracket-role i)
                 (face (rgb-lighten bg 0.55) bg '()))
      (hash-set! h (bracket-match-role-of (bracket-bracket-role i))
                 (face (rgb-lighten bg 0.90) bg '(bold))))
    h))

(define (sexp-role->face role)
  (and role (hash-ref role->face-table role #f)))

(define (sexp-scan->face-lines scan cursor)
  (define role-lines (sexp-scan->matched-role-lines scan cursor))
  (for/vector ([rv (in-vector role-lines)])
    (define faces
      (for/vector ([r (in-vector rv)])
        (sexp-role->face r)))
    (if (for/and ([f (in-vector faces)]) (not f))
        #f
        faces)))
