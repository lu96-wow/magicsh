#lang racket

;;; rebuild/magicsh/ui/panel.rkt - floating panels and pure screen composition
;;;
;;; Responsibility:
;;;   * panel = rect + depth + optional borders + semantic border face + content
;;;   * floating windows are just panels with higher depth
;;;   * compose base screen with panels; higher depth/later panels occlude lower
;;;   * whole-panel rectangle clears/occludes lower layers (including blanks)
;;;   * output is a new screen; no terminal IO

(require racket/list
         "geometry.rkt")

(provide
 (struct-out panel)
 make-panel panel-content-rect
 compose-panels)

(struct panel (id rect deep borders border-face content) #:transparent)

(define (make-panel id rect
                    #:deep [deep 0]
                    #:borders [borders '()]
                    #:border-face [border-face #f]
                    #:content [content #f])
  (unless (rect? rect)
    (error 'make-panel "rect required"))
  (for ([b (in-list borders)])
    (unless (memq b '(up right down left))
      (error 'make-panel "unknown border side: ~a" b)))
  (panel id rect deep borders border-face content))

(define (panel-content-rect p)
  (define b (panel-borders p))
  (rect-inset (panel-rect p)
              (if (memq 'up b) 1 0)
              (if (memq 'right b) 1 0)
              (if (memq 'down b) 1 0)
              (if (memq 'left b) 1 0)))

(define (grid-set! grid r c v)
  (when (and (>= r 0) (< r (vector-length grid))
             (>= c 0) (< c (vector-length (vector-ref grid 0))))
    (vector-set! (vector-ref grid r) c v)))

(define (clear-rect! grid rect)
  (define x0 (max 0 (rect-x rect)))
  (define y0 (max 0 (rect-y rect)))
  (define x1 (min (vector-length (vector-ref grid 0)) (rect-right rect)))
  (define y1 (min (vector-length grid) (rect-bottom rect)))
  (for ([r (in-range y0 y1)])
    (for ([c (in-range x0 x1)])
      (grid-set! grid r c #f))))

(define (draw-border! grid p)
  (define rect (panel-rect p))
  (define face (panel-border-face p))
  (define x (rect-x rect)) (define y (rect-y rect))
  (define w (rect-w rect)) (define h (rect-h rect))
  (define (setch! r c ch) (grid-set! grid r c (cons ch face)))
  (when (memq 'up (panel-borders p))
    (for ([c (in-range x (+ x w))])
      (setch! y c #\-)))
  (when (memq 'down (panel-borders p))
    (for ([c (in-range x (+ x w))])
      (setch! (+ y h -1) c #\-)))
  (when (memq 'left (panel-borders p))
    (for ([r (in-range y (+ y h))])
      (setch! r x #\|)))
  (when (memq 'right (panel-borders p))
    (for ([r (in-range y (+ y h))])
      (setch! r (+ x w -1) #\|)))
  ;; corners when both sides present
  (when (and (memq 'up (panel-borders p)) (memq 'left (panel-borders p)))
    (setch! y x #\+))
  (when (and (memq 'up (panel-borders p)) (memq 'right (panel-borders p)))
    (setch! y (+ x w -1) #\+))
  (when (and (memq 'down (panel-borders p)) (memq 'left (panel-borders p)))
    (setch! (+ y h -1) x #\+))
  (when (and (memq 'down (panel-borders p)) (memq 'right (panel-borders p)))
    (setch! (+ y h -1) (+ x w -1) #\+)))

(define (draw-content! grid p)
  (define content (panel-content p))
  (when content
    (define cr (panel-content-rect p))
    (define ox (rect-x cr)) (define oy (rect-y cr))
    (define cw (screen-width content))
    (define ch (screen-height content))
    (for ([r (in-range ch)])
      (define tr (+ oy r))
      (when (and (>= tr (rect-y cr))
                 (< tr (rect-bottom cr))
                 (< tr (vector-length grid)))
        (define cells (row->cells cw (screen-row content r)))
        (for ([c (in-range cw)])
          (define tc (+ ox c))
          (when (and (>= tc (rect-x cr))
                     (< tc (rect-right cr))
                     (< tc (vector-length (vector-ref grid 0))))
            (define cell (vector-ref cells c))
            (when cell
              (vector-set! (vector-ref grid tr) tc cell))))))))

(define (screen->grid s)
  (define w (screen-width s))
  (define h (screen-height s))
  (for/vector ([r (in-range h)])
    (row->cells w (screen-row s r))))

(define (grid->screen grid cursors regions)
  (define h (vector-length grid))
  (define w (if (zero? h) 0 (vector-length (vector-ref grid 0))))
  (define rows
    (for/vector ([r (in-range h)])
      (cells->runs (vector-ref grid r))))
  (screen w h rows cursors regions))

(define (compose-panels base panels)
  (define grid (screen->grid base))
  (define width (screen-width base))
  (define height (screen-height base))
  ;; stable ascending draw order: deep small first, same deep earlier first
  (define ordered
    (sort (for/list ([p (in-list panels)] [i (in-naturals)])
            (list i p))
          (λ (a b)
            (define pa (cadr a)) (define pb (cadr b))
            (cond [(< (panel-deep pa) (panel-deep pb)) #t]
                  [(> (panel-deep pa) (panel-deep pb)) #f]
                  [else (< (car a) (car b))]))))
  (for ([ip (in-list ordered)])
    (define p (cadr ip))
    (clear-rect! grid (panel-rect p))
    (draw-border! grid p)
    (draw-content! grid p))
  (define (covered? row col)
    (ormap (λ (p) (rect-contains? (panel-rect p) col row)) panels))
  (define cursors*
    (filter (λ (c) (not (covered? (cursor-row c) (cursor-column c))))
            (screen-cursors base)))
  (define regions*
    (filter (λ (g) (not (covered? (region-row g) (region-start-column g))))
            (screen-regions base)))
  (grid->screen grid cursors* regions*))
