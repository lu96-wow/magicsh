#lang racket

;;; magicsh/ui/core/stack.rkt - bottom window stack + split layout (pure)
;;;
;;; The input-time state has only bottom windows.  They are organized as:
;;;   bottom-stack
;;;     layers (top-to-bottom)
;;;       layer = horizontal band, one or more windows left-to-right
;;;
;;; Each layer has an optional fixed outer height; otherwise its height is the
;;; max preferred-height of visible windows, optionally scaled by the usable
;;; terminal height (`height-ratio`) and clamped by `min-height`/`max-height`.
;;; Windows in one layer share width by normalized positive weights (ratios).
;;; Layout is tiled: the stack takes outer rows from the bottom of the usable
;;; rect, the live input area gets the remaining top rows (always at least one
;;; row).

(require racket/list
         "../render/geometry.rkt"
         "window.rkt")

(provide
 (struct-out bottom-slot)
 make-bottom-slot
 (struct-out bottom-layer)
 make-bottom-layer
 bottom-layer-windows
 bottom-layer-visible-slots
 (struct-out bottom-stack)
 make-bottom-stack empty-bottom-stack
 bottom-stack-ref bottom-stack-window-ids bottom-stack-all-windows
 bottom-stack-visible-windows bottom-stack-layers
 bottom-stack-focus-id bottom-stack-focus-window bottom-stack-set-focus
 bottom-stack-add-layer bottom-stack-add-layer-top bottom-stack-add-layer-bottom
 bottom-stack-add-window
 bottom-stack-split-window
 bottom-stack-remove-window bottom-stack-update-window
 bottom-stack-set-window-weight
 bottom-stack-remove-layer bottom-stack-set-layer-height
 bottom-stack-set-layer-sizing
 (struct-out bottom-layout)
 layout-bottom-stack
 bottom-layout-input-rect bottom-layout-stack-rect
 bottom-layout-window-rect bottom-layout-layer-rect
 bottom-layout-total-height
 default-dock-height-ratio default-dock-min-height)

;; slot = window + positive layout weight/ratio
(struct bottom-slot (window weight) #:transparent)

(define (check-weight who w)
  (unless (and (real? w) (> w 0) (not (nan? w)) (not (infinite? w)))
    (error who "weight must be a positive number: ~s" w))
  w)

(define (make-bottom-slot w [weight 1])
  (unless (window? w) (error 'make-bottom-slot "expected window: ~s" w))
  (bottom-slot w (check-weight 'make-bottom-slot weight)))

;; Layer sizing:
;;   height       : #f auto | positive exact integer fixed outer rows
;;   height-ratio : #f | positive ratio in (0,1] of usable rows (auto layers)
;;   min-height   : #f | positive exact integer outer rows
;;   max-height   : #f | positive exact integer outer rows
(struct bottom-layer
  (id slots height height-ratio min-height max-height)
  #:transparent)

(define (check-height-ratio who r)
  (unless (or (not r)
              (and (real? r) (> r 0) (<= r 1)
                   (not (nan? r)) (not (infinite? r))))
    (error who "height-ratio must be #f or a number in (0, 1]: ~s" r))
  r)

(define (check-optional-height who label h)
  (unless (or (not h) (and (exact-positive-integer? h)))
    (error who "~a must be #f or a positive integer: ~s" label h))
  h)

(define (check-height-bounds who min-height max-height)
  (when (and min-height max-height (> min-height max-height))
    (error who "min-height cannot exceed max-height: ~s > ~s"
           min-height max-height)))

(define (make-bottom-layer id windows
                           #:height [height #f]
                           #:weights [weights #f]
                           #:height-ratio [height-ratio #f]
                           #:min-height [min-height #f]
                           #:max-height [max-height #f])
  (unless (symbol? id)
    (error 'make-bottom-layer "layer id must be a symbol: ~s" id))
  (unless (list? windows)
    (error 'make-bottom-layer "windows must be a list"))
  (for ([w (in-list windows)])
    (unless (window? w) (error 'make-bottom-layer "expected window: ~s" w)))
  (define ws
    (cond
      [(not weights) (make-list (length windows) 1)]
      [else
       (unless (and (list? weights) (= (length weights) (length windows)))
         (error 'make-bottom-layer "weights length must match windows"))
       (map (λ (x) (check-weight 'make-bottom-layer x)) weights)]))
  (check-optional-height 'make-bottom-layer "height" height)
  (check-height-ratio 'make-bottom-layer height-ratio)
  (check-optional-height 'make-bottom-layer "min-height" min-height)
  (check-optional-height 'make-bottom-layer "max-height" max-height)
  (check-height-bounds 'make-bottom-layer min-height max-height)
  (bottom-layer id (map bottom-slot windows ws)
                height height-ratio min-height max-height))

(define (bottom-layer-windows layer)
  (map bottom-slot-window (bottom-layer-slots layer)))

(define (bottom-layer-visible-slots layer)
  (filter (λ (s) (window-visible? (bottom-slot-window s)))
          (bottom-layer-slots layer)))

(define (layer-visible-window-ids layer)
  (map (λ (s) (window-id (bottom-slot-window s)))
       (bottom-layer-visible-slots layer)))

;; ── stack state ───────────────────────────────────────────────────────

(struct bottom-stack
  (layers       ; listof bottom-layer, top -> bottom
   focus)       ; 'input | window-id
  #:transparent)

(define (all-stack-windows layers)
  (append* (for/list ([l (in-list layers)])
             (bottom-layer-windows l))))

(define (collect-window-ids layers)
  (map window-id (all-stack-windows layers)))

(define (check-unique-ids layers)
  (define ids (collect-window-ids layers))
  (define l1 (length ids))
  (define l2 (length (remove-duplicates ids)))
  (unless (= l1 l2)
    (error 'bottom-stack "duplicate window id in stack: ~a" ids))
  (when (member 'input ids)
    (error 'bottom-stack "window id 'input is reserved"))
  layers)

(define (normalize-focus layers focus)
  (cond
    [(eq? focus 'input) 'input]
    [(not focus) 'input]
    [else
     (define w
       (for/first ([win (in-list (all-stack-windows layers))]
                   #:when (equal? (window-id win) focus))
         win))
     (if (and w (window-can-focus? w))
         focus
         'input)]))

(define (make-bottom-stack layers [focus 'input])
  (unless (list? layers)
    (error 'make-bottom-stack "layers must be a list"))
  (for ([l (in-list layers)])
    (unless (bottom-layer? l)
      (error 'make-bottom-stack "expected bottom-layer, got: ~s" l)))
  (check-unique-ids layers)
  (define layer-ids (map bottom-layer-id layers))
  (unless (= (length layer-ids) (length (remove-duplicates layer-ids)))
    (error 'make-bottom-stack "duplicate layer id"))
  (bottom-stack layers (normalize-focus layers focus)))

;; Shared responsive sizing policy for built-in bottom dock layers
;; (completion/docs/notices): scale with usable rows, keep one content row
;; plus borders at minimum, and never exceed the window preferred-height.
(define default-dock-height-ratio 0.4)
(define default-dock-min-height 3)

(define empty-bottom-stack (bottom-stack '() 'input))

(define (bottom-stack-normalize st)
  (define f (normalize-focus (bottom-stack-layers st)
                             (bottom-stack-focus st)))
  (if (equal? f (bottom-stack-focus st))
      st
      (struct-copy bottom-stack st [focus f])))

(define (bottom-stack-ref st id)
  (for/first ([w (in-list (all-stack-windows (bottom-stack-layers st)))]
              #:when (equal? (window-id w) id))
    w))

(define (bottom-stack-all-windows st)
  (all-stack-windows (bottom-stack-layers st)))

(define (bottom-stack-visible-windows st)
  (filter window-visible? (bottom-stack-all-windows st)))

(define (bottom-stack-window-ids st)
  (map window-id (bottom-stack-all-windows st)))

(define (bottom-stack-focus-id st) (bottom-stack-focus st))

(define (bottom-stack-focus-window st)
  (define id (bottom-stack-focus st))
  (and id (not (eq? id 'input)) (bottom-stack-ref st id)))

;; Focus only changes to 'input or an existing visible+focusable window.
(define (bottom-stack-set-focus st id)
  (cond
    [(eq? id 'input)
     (if (eq? (bottom-stack-focus st) 'input)
         st
         (struct-copy bottom-stack st [focus 'input]))]
    [else
     (define w (and id (bottom-stack-ref st id)))
     (cond
       [(and w (window-can-focus? w))
        (if (equal? id (bottom-stack-focus st))
            st
            (struct-copy bottom-stack st [focus id]))]
       [else st])]))

(define (wrap-stack st layers)
  (bottom-stack-normalize (struct-copy bottom-stack st [layers layers])))

;; ── layer/window operations ───────────────────────────────────────────

(define (find-layer-index layers layer-id)
  (for/first ([l (in-list layers)] [i (in-naturals)]
              #:when (equal? (bottom-layer-id l) layer-id))
    i))

(define (layer-has-window? layer wid)
  (for/or ([w (in-list (bottom-layer-windows layer))])
    (equal? (window-id w) wid)))

(define (bottom-stack-add-layer st layer #:position [position 'top])
  (unless (bottom-layer? layer)
    (error 'bottom-stack-add-layer "expected bottom-layer"))
  (unless (memq position '(top bottom))
    (error 'bottom-stack-add-layer "position must be top or bottom: ~s" position))
  (define layers (bottom-stack-layers st))
  (when (find-layer-index layers (bottom-layer-id layer))
    (error 'bottom-stack-add-layer "duplicate layer id: ~a" (bottom-layer-id layer)))
  (define layers*
    (case position
      [(top) (cons layer layers)]
      [(bottom) (append layers (list layer))]))
  (check-unique-ids layers*)
  (wrap-stack st layers*))

(define (bottom-stack-add-layer-top st layer)
  (bottom-stack-add-layer st layer #:position 'top))
(define (bottom-stack-add-layer-bottom st layer)
  (bottom-stack-add-layer st layer #:position 'bottom))

(define (bottom-stack-add-window st layer-id w #:weight [weight 1])
  (unless (window? w) (error 'bottom-stack-add-window "expected window"))
  (when (bottom-stack-ref st (window-id w))
    (error 'bottom-stack-add-window "duplicate window id: ~a" (window-id w)))
  (define slot (make-bottom-slot w weight))
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (if (equal? (bottom-layer-id l) layer-id)
          (struct-copy bottom-layer l [slots (append (bottom-layer-slots l) (list slot))])
          l)))
  (when (not (ormap (λ (l) (equal? (bottom-layer-id l) layer-id)) layers))
    (error 'bottom-stack-add-window "layer not found: ~a" layer-id))
  (wrap-stack st layers))

;; Split a target window horizontally by inserting new-window in the same
;; layer.  side='left inserts before target, side='right inserts after.
(define (bottom-stack-split-window st target-id new-window
                                   #:side [side 'right]
                                   #:weight [weight 1])
  (unless (window? new-window) (error 'bottom-stack-split-window "expected window"))
  (unless (memq side '(left right))
    (error 'bottom-stack-split-window "side must be left or right: ~s" side))
  (when (bottom-stack-ref st (window-id new-window))
    (error 'bottom-stack-split-window "duplicate window id: ~a"
           (window-id new-window)))
  (define slot (make-bottom-slot new-window weight))
  (define found? #f)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (if (and (not found?) (layer-has-window? l target-id))
          (begin
            (set! found? #t)
            (struct-copy
             bottom-layer l
             [slots
              (let loop ([ss (bottom-layer-slots l)] [acc '()])
                (cond
                  [(null? ss) (reverse (cons slot acc))]
                  [(equal? (window-id (bottom-slot-window (car ss))) target-id)
                   (define before (reverse acc))
                   (if (eq? side 'left)
                       (append before (list slot (car ss)) (cdr ss))
                       (append before (list (car ss) slot) (cdr ss)))]
                  [else (loop (cdr ss) (cons (car ss) acc))]))]))
          l)))
  (if found? (wrap-stack st layers) st))

(define (bottom-stack-remove-window st id)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))]
               #:do [(define slots
                       (for/list ([s (in-list (bottom-layer-slots l))]
                                  #:unless (equal? (window-id (bottom-slot-window s)) id))
                         s))]
               #:when (pair? slots))
      (struct-copy bottom-layer l [slots slots])))
  (wrap-stack st layers))

(define (bottom-stack-update-window st id f)
  (define changed? #f)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (struct-copy
       bottom-layer l
       [slots
        (for/list ([s (in-list (bottom-layer-slots l))])
          (define w (bottom-slot-window s))
          (if (equal? (window-id w) id)
              (begin (set! changed? #t)
                     (struct-copy bottom-slot s [window (f w)]))
              s))])))
  (if changed? (wrap-stack st layers) st))

(define (bottom-stack-set-window-weight st id weight)
  (check-weight 'bottom-stack-set-window-weight weight)
  (define changed? #f)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (struct-copy
       bottom-layer l
       [slots
        (for/list ([s (in-list (bottom-layer-slots l))])
          (if (equal? (window-id (bottom-slot-window s)) id)
              (begin (set! changed? #t)
                     (struct-copy bottom-slot s [weight weight]))
              s))])))
  (if changed? (wrap-stack st layers) st))

(define (bottom-stack-remove-layer st layer-id)
  (wrap-stack
   st
   (for/list ([l (in-list (bottom-stack-layers st))]
              #:unless (equal? (bottom-layer-id l) layer-id))
     l)))

(define (bottom-stack-set-layer-height st layer-id height)
  (check-optional-height 'bottom-stack-set-layer-height "height" height)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (if (equal? (bottom-layer-id l) layer-id)
          (struct-copy bottom-layer l [height height])
          l)))
  (wrap-stack st layers))

;; Replace a layer's complete sizing policy.  Any omitted keyword resets that
;; field to its automatic/default value.
(define (bottom-stack-set-layer-sizing st layer-id
                                       #:height [height #f]
                                       #:height-ratio [height-ratio #f]
                                       #:min-height [min-height #f]
                                       #:max-height [max-height #f])
  (check-optional-height 'bottom-stack-set-layer-sizing "height" height)
  (check-height-ratio 'bottom-stack-set-layer-sizing height-ratio)
  (check-optional-height 'bottom-stack-set-layer-sizing "min-height" min-height)
  (check-optional-height 'bottom-stack-set-layer-sizing "max-height" max-height)
  (check-height-bounds 'bottom-stack-set-layer-sizing min-height max-height)
  (define layers
    (for/list ([l (in-list (bottom-stack-layers st))])
      (if (equal? (bottom-layer-id l) layer-id)
          (struct-copy bottom-layer l
                       [height height]
                       [height-ratio height-ratio]
                       [min-height min-height]
                       [max-height max-height])
          l)))
  (wrap-stack st layers))

;; ── layout ────────────────────────────────────────────────────────────

(struct bottom-layout
  (input-rect stack-rect layer-rects window-rects total-height)
  #:transparent)

(define (layer-preferred-height visible-slots)
  (define hs
    (filter values
            (for/list ([s (in-list visible-slots)])
              (window-preferred-height (bottom-slot-window s)))))
  (if (pair? hs) (apply max hs) 3))

;; Desired outer height for one layer.  Fixed heights win; auto layers use the
;; largest window preferred-height.  When a height-ratio is present the layer
;; shrinks proportionally with the usable terminal height but never grows
;; beyond its preferred content height; explicit min/max bounds clamp it.
(define (layer-desired-height layer visible-slots usable-height)
  (define fixed (bottom-layer-height layer))
  (define ratio (bottom-layer-height-ratio layer))
  (define min-h (or (bottom-layer-min-height layer) 1))
  (define max-h (bottom-layer-max-height layer))
  (define natural
    (cond
      [(and fixed (positive? fixed)) fixed]
      [else (layer-preferred-height visible-slots)]))
  (define target
    (cond
      [(and (not fixed) ratio)
       (define scaled
         (max 1 (inexact->exact (round (* usable-height ratio)))))
       (max min-h (min natural scaled))]
      [else natural]))
  (define with-min (max min-h target))
  (if max-h (min max-h with-min) with-min))

;; Allocate horizontal widths inside a layer rect by normalized weights.
(define (split-layer-widths layer-rect slots)
  (define n (length slots))
  (cond
    [(zero? n) '()]
    [else
     (define total-w
       (for/sum ([s (in-list slots)]) (bottom-slot-weight s)))
     (define x0 (rect-x layer-rect))
     (define width (rect-w layer-rect))
     (define-values (rects _cum _x)
       (for/fold ([acc '()] [cum 0] [x x0]) ([s (in-list slots)])
         (define next-cum (+ cum (bottom-slot-weight s)))
         (define next-x
           (if (= next-cum total-w)
               (+ x0 width)
               (inexact->exact
                (round (+ x0 (* width (/ next-cum total-w)))))))
         (define r (rect x (rect-y layer-rect)
                         (max 0 (- next-x x)) (rect-h layer-rect)))
         (values (cons (cons s r) acc) next-cum next-x)))
     (reverse rects)]))

(define (layout-bottom-stack stack usable-rect)
  (define uh (rect-h usable-rect))
  (define max-stack-h (max 0 (sub1 uh)))
  ;; Keep only layers with visible windows.
  (define entries
    (for/list ([l (in-list (bottom-stack-layers stack))]
               #:do [(define slots (bottom-layer-visible-slots l))]
               #:when (pair? slots))
      (list l slots (layer-desired-height l slots uh)
            (or (bottom-layer-min-height l) 0))))
  ;; Allocate bottom-up: first reserve explicit minimum heights, then give
  ;; remaining rows to layers bottom-up up to their desired heights.  Bottom
  ;; layers keep priority and the input always keeps at least one row.
  (define bottom-up (reverse entries))
  (define min-alloc
    (let loop ([es bottom-up] [remaining max-stack-h] [acc '()])
      (cond
        [(null? es) (reverse acc)]
        [else
         (define e (car es))
         (define desired (caddr e))
         (define min-h (min desired (cadddr e)))
         (define take (min min-h remaining))
         (loop (cdr es) (- remaining take) (cons take acc))])))
  (define-values (final-alloc _remaining)
    (for/fold ([acc '()] [remaining (- max-stack-h
                                        (for/sum ([h (in-list min-alloc)]) h))])
              ([e (in-list bottom-up)] [base (in-list min-alloc)])
      (define desired (caddr e))
      (define extra (min (max 0 (- desired base)) remaining))
      (values (cons (+ base extra) acc) (- remaining extra))))
  (define allocated
    (for/list ([e (in-list (reverse bottom-up))] ; top -> bottom
               [h (in-list final-alloc)]        ; top -> bottom
               #:when (> h 0))
      (list (car e) (cadr e) h)))
  (define total (for/sum ([e (in-list allocated)]) (caddr e)))
  (define ux (rect-x usable-rect))
  (define uy (rect-y usable-rect))
  (define uw (rect-w usable-rect))
  (define stack-top (+ uy (- uh total)))
  (define-values (layer-rects window-rects _y)
    (for/fold ([lr '()] [wr '()] [y stack-top])
              ([e (in-list allocated)])
      (define layer (car e))
      (define slots (cadr e))
      (define h (caddr e))
      (define lr-rect (rect ux y uw h))
      (define pieces (split-layer-widths lr-rect slots))
      (define wr*
        (append wr
                (for/list ([p (in-list pieces)])
                  (cons (window-id (bottom-slot-window (car p))) (cdr p)))))
      (values (cons (cons (bottom-layer-id layer) lr-rect) lr)
              wr*
              (+ y h))))
  (define input-h (max 1 (- uh total)))
  (bottom-layout (rect ux uy uw input-h)
                 (rect ux stack-top uw total)
                 (make-immutable-hash layer-rects)
                 (make-immutable-hash window-rects)
                 total))

(define (bottom-layout-window-rect layout id)
  (hash-ref (bottom-layout-window-rects layout) id #f))
(define (bottom-layout-layer-rect layout id)
  (hash-ref (bottom-layout-layer-rects layout) id #f))
