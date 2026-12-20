#lang racket

;;; rebuild/magicsh/ui/geometry.rkt - physical view geometry: rects, runs, cursors, regions, screens
;;;
;;; Responsibility: pure screen frame data used by the input-time UI model.
;;; Coordinates are 0-based display cells/columns; screen rows are vectors of
;;; horizontal runs, and each run carries a semantic face (or #f default).

(require (only-in tui/base-char/screen/width char-width))

(provide
 (struct-out rect) rect-right rect-bottom rect-inset
 rect-contains? rect-clip-row
 (struct-out run) make-run run-length
 (struct-out cursor)
 (struct-out region)
 (struct-out screen)
 row->cells cells->runs
 make-screen empty-screen screen-row screen-rows
 screen-add-cursor screen-primary-cursor
 runs-shift runs-extent empty-row?)

(struct rect (x y w h) #:transparent)

(define (rect-right r) (+ (rect-x r) (rect-w r)))
(define (rect-bottom r) (+ (rect-y r) (rect-h r)))

(define (rect-contains? r col row)
  (and (>= col (rect-x r)) (< col (rect-right r))
       (>= row (rect-y r)) (< row (rect-bottom r))))

(define (rect-inset r top right bottom left)
  (rect (+ (rect-x r) left)
        (+ (rect-y r) top)
        (max 0 (- (rect-w r) left right))
        (max 0 (- (rect-h r) top bottom))))

(define (rect-clip-row r row)
  (if (and (>= row (rect-y r)) (< row (rect-bottom r)))
      row
      #f))

;; row runs: column is display column relative to the row origin
(struct run (column text face) #:transparent)

(define (make-run column text [face #f])
  (run column text face))

(define (run-length r)
  (for/sum ([ch (in-string (run-text r))]) (char-width ch)))

;; cursors/regions live in the same screen-local row/column coordinates
(struct cursor (row column primary?) #:transparent)
(struct region (row start-column end-column primary?) #:transparent)

(struct screen (width height rows cursors regions) #:transparent)

(define (empty-screen width height)
  (make-screen width height
               (make-vector height '())
               '()
               '()))

(define (make-screen width height rows [cursors '()] [regions '()])
  (unless (and (exact-nonnegative-integer? width)
               (exact-nonnegative-integer? height))
    (error 'make-screen "invalid screen size"))
  (define rv (if (vector? rows) rows (list->vector rows)))
  (unless (= (vector-length rv) height)
    (error 'make-screen "rows length must equal height"))
  (screen width height rv cursors regions))

(define (screen-row s row)
  (vector-ref (screen-rows s) row))

(define (screen-add-cursor s row col [primary? #t])
  (screen (screen-width s) (screen-height s) (screen-rows s)
          (append (screen-cursors s) (list (cursor row col primary?)))
          (screen-regions s)))

(define (screen-primary-cursor s)
  (for/first ([c (in-list (screen-cursors s))]
              #:when (cursor-primary? c))
    c))

(define (empty-row? row) (null? row))

(define (runs-shift runs dx)
  (if (zero? dx)
      runs
      (for/list ([r (in-list runs)])
        (run (+ dx (run-column r)) (run-text r) (run-face r)))))

(define (runs-extent runs)
  (if (null? runs)
      (values #f #f)
      (values (apply min (map run-column runs))
              (apply max (map (λ (r) (+ (run-column r) (run-length r))) runs)))))

;; convert a single row of runs to cells; returns vector of
;; #f | 'tail | (cons char face)
(define (row->cells width row)
  (define cells (make-vector width #f))
  (for ([r (in-list row)])
    (define col (run-column r))
    (for ([ch (in-string (run-text r))])
      (define cw (char-width ch))
      (when (and (> cw 0) (>= col 0) (< col width))
        (vector-set! cells col (cons ch (run-face r)))
        (when (and (= cw 2) (< (add1 col) width))
          (vector-set! cells (add1 col) 'tail)))
      (set! col (+ col cw))))
  cells)

(define (cells->runs cells)
  (define width (vector-length cells))
  (define out '())
  (define start #f)
  (define face #f)
  (define end 0)
  (define chars '())
  (define (flush!)
    (when start
      (set! out (cons (run start (list->string (reverse chars)) face) out))
      (set! start #f) (set! face #f) (set! chars '())))
  (for ([i (in-range width)])
    (define cell (vector-ref cells i))
    (cond
      [(or (not cell) (eq? cell 'tail)) (flush!)]
      [else
       (define ch (car cell))
       (define f (cdr cell))
       (define cw (char-width ch))
       (cond
         [(and start (equal? f face) (= i end))
          (set! chars (cons ch chars))
          (set! end (+ i cw))]
         [else
          (flush!)
          (set! start i) (set! face f)
          (set! chars (list ch))
          (set! end (+ i cw))])]))
  (flush!)
  (reverse out))
