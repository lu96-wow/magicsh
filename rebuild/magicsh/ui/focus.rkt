#lang racket

;;; rebuild/magicsh/ui/focus.rkt - pure multi-window focus logic
;;;
;;; Mirrors edit-tui/core/focus/model.rkt in spirit: focus navigation only
;;; considers visible + focusable windows, mouse hit-testing respects stacking
;;; (depth + list order), and directional navigation picks the geometric
;;; nearest visible/focusable window in that direction.

(require "geometry.rkt"
         "window.rkt")

(provide
 focusable-window?
 focusable-windows
 focus-window-at
 focus-neighbor
 focus-cycle)

(define (focusable-window? w)
  (window-can-focus? w))

(define (focusable-windows ws)
  (filter window-can-focus? (window-state-windows ws)))

;; Topmost visible window at a terminal cell (depth first, later list entry
;; wins ties).  Returns a window value or #f.
(define (top-window-at ws row col)
  (for/fold ([best #f]) ([w (in-list (window-state-windows ws))])
    (cond
      [(not (window-visible? w)) best]
      [(not (rect-contains? (window-rect w) col row)) best]
      [(or (not best)
           (> (window-depth w) (window-depth best)))
       w]
      [else best])))

;; Terminal coordinate hit-test -> focusable window id | #f.
(define (focus-window-at ws row col)
  (define w (top-window-at ws row col))
  (and w (window-can-focus? w) (window-id w)))

;; Directional navigation over visible + focusable windows.  Unlike a strict
;; tiled layout, magicsh docks/overlays windows (e.g. the bottom completion
;; window overlaps the full-screen input window), so containment still counts
;; as being in the requested direction: we compare centers and prefer the
;; nearest aligned window.
(define (focus-neighbor ws from-id dir)
  (define from (and from-id (window-state-ref ws from-id)))
  (unless (memq dir '(up down left right))
    (error 'focus-neighbor "direction must be up/down/left/right: ~s" dir))
  (cond
    [(not from) #f]
    [else
     (define fr (window-rect from))
     (define fc (rect-center fr))
     (define candidates (filter (λ (w) (not (equal? (window-id w) from-id)))
                                (focusable-windows ws)))
     (define oriented
       (for/list ([w (in-list candidates)]
                  #:when (in-direction? dir fc (rect-center (window-rect w))))
         w))
     (define best
       (for/fold ([best #f]) ([w (in-list oriented)])
         (cond
           [(not best) w]
           [(window-nearer? dir fr w best) w]
           [else best])))
     (and best (window-id best))]))

(define (rect-center r)
  (cons (+ (rect-x r) (quotient (rect-w r) 2))
        (+ (rect-y r) (quotient (rect-h r) 2))))

(define (in-direction? dir from-center to-center)
  (case dir
    [(up) (< (cdr to-center) (cdr from-center))]
    [(down) (> (cdr to-center) (cdr from-center))]
    [(left) (< (car to-center) (car from-center))]
    [(right) (> (car to-center) (car from-center))]))

(define (axis-overlap dir r1 r2)
  (case dir
    [(up down) (- (min (rect-right r1) (rect-right r2))
                  (max (rect-x r1) (rect-x r2)))]
    [(left right) (- (min (rect-bottom r1) (rect-bottom r2))
                     (max (rect-y r1) (rect-y r2)))]))

(define (edge-gap dir r1 r2)
  (case dir
    [(up) (max 0 (- (rect-y r1) (rect-bottom r2)))]
    [(down) (max 0 (- (rect-y r2) (rect-bottom r1)))]
    [(left) (max 0 (- (rect-x r1) (rect-right r2)))]
    [(right) (max 0 (- (rect-x r2) (rect-right r1)))]))

(define (center-distance dir r1 r2)
  (define c1 (rect-center r1))
  (define c2 (rect-center r2))
  (case dir
    [(up down) (abs (- (cdr c1) (cdr c2)))]
    [(left right) (abs (- (car c1) (car c2)))]))

;; Prefer aligned (positive overlap), then smaller edge gap, then center
;; distance.  All comparisons keep the earlier window on full ties.
(define (window-nearer? dir ref a b)
  (define ra (window-rect a))
  (define rb (window-rect b))
  (define oa (axis-overlap dir ref ra))
  (define ob (axis-overlap dir ref rb))
  (cond
    [(not (equal? (> oa 0) (> ob 0))) (> oa 0)]
    [else
     (define ga (edge-gap dir ref ra))
     (define gb (edge-gap dir ref rb))
     (cond
       [(< ga gb) #t]
       [(> ga gb) #f]
       [else (< (center-distance dir ref ra)
                (center-distance dir ref rb))])]))

;; Cycle focus through visible+focusable windows in window list order.
(define (focus-cycle ws [step 1])
  (define fs (focusable-windows ws))
  (cond
    [(null? fs) #f]
    [else
     (define ids (map window-id fs))
     (define cur (window-state-focus ws))
     (define idx (or (for/first ([id (in-list ids)] [i (in-naturals)]
                                 #:when (equal? id cur))
                       i)
                     0))
     (define n (length ids))
     (list-ref ids (modulo (+ idx step) n))]))
