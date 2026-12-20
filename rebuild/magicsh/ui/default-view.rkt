#lang racket

;;; rebuild/magicsh/ui/default-view.rkt
;;;
;;; Default pure renderer for the REPL UI.  It turns ui-state + ui-context into
;;; a screen; no terminal IO and no ANSI bytes are produced here.  Geometry
;;; comes from each window's logical rect (the input view workspace owns the
;;; live input geometry).
;;;
;;; Rendering pipeline:
;;;   base input screen (live input view)
;;;   + visible non-input windows in depth/list order (completion document dock)
;;;   -> composed screen with focus-aware cursor.

(require racket/list
         "state.rkt"
         "context.rkt"
         "input-view.rkt"
         "geometry.rkt"
         "viewport.rkt"
         "window.rkt"
         "completion.rkt"
         "profile-view.rkt")

(provide ui-render render-input-screen)

(define (render-input-screen st _ctx)
  (define iv (ui-state-input st))
  (define layout (layout-input iv))
  (define-values (rows cols) (input-view-terminal-size iv))
  (define top-row (input-layout-top-row layout))
  (define anchor-col (input-view-anchor-col iv))
  (define lines (input-layout-lines layout))
  (define width (input-layout-width layout))
  (define visible (input-layout-visible-vrows layout))
  (define row-vec (make-vector rows '()))
  (for ([j (in-range (vector-length visible))])
    (define r (+ top-row j))
    (when (and (>= r 0) (< r rows))
      (vector-set! row-vec r
                   (runs-shift (project-vrow lines (vector-ref visible j)
                                             width)
                               anchor-col))))
  (define tp (input-layout-cursor-terminal layout))
  (define cr (terminal-point-row tp))
  (define cc (terminal-point-col tp))
  (define cursors
    (if (and (>= cr 0) (< cr rows) (>= cc 0) (< cc cols))
        (list (cursor cr cc #t))
        '()))
  (make-screen cols rows row-vec cursors '()))

;; ── grid composition for logical windows ─────────────────────────────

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

(define (grid-set! grid row col v)
  (when (and (>= row 0) (< row (vector-length grid))
             (>= col 0) (< col (vector-length (vector-ref grid 0))))
    (vector-set! (vector-ref grid row) col v)))

(define (clear-rect! grid r)
  (define w (vector-length (vector-ref grid 0)))
  (define h (vector-length grid))
  (define x0 (max 0 (rect-x r)))
  (define y0 (max 0 (rect-y r)))
  (define x1 (min w (rect-right r)))
  (define y1 (min h (rect-bottom r)))
  (for ([row (in-range y0 y1)])
    (for ([col (in-range x0 x1)])
      (grid-set! grid row col #f))))

(define (draw-window-border! grid w frame-face)
  (define r (window-rect w))
  (define borders (window-borders w))
  (define x (rect-x r))
  (define y (rect-y r))
  (define width (rect-w r))
  (define height (rect-h r))
  (define (put! row col ch)
    (when (>= row 0) (grid-set! grid row col (cons ch frame-face))))
  (when (memq 'up borders)
    (for ([col (in-range x (+ x width))]) (put! y col #\-)))
  (when (memq 'down borders)
    (for ([col (in-range x (+ x width))]) (put! (+ y height -1) col #\-)))
  (when (memq 'left borders)
    (for ([row (in-range y (+ y height))]) (put! row x #\|)))
  (when (memq 'right borders)
    (for ([row (in-range y (+ y height))]) (put! row (+ x width -1) #\|)))
  (when (and (memq 'up borders) (memq 'left borders)) (put! y x #\+))
  (when (and (memq 'up borders) (memq 'right borders))
    (put! y (+ x width -1) #\+))
  (when (and (memq 'down borders) (memq 'left borders))
    (put! (+ y height -1) x #\+))
  (when (and (memq 'down borders) (memq 'right borders))
    (put! (+ y height -1) (+ x width -1) #\+)))

(define (theme-face theme role)
  (theme-role-face theme role))

(define (completion-document-for w theme)
  (define cs (window-content w))
  (define inner (window-content-rect w))
  (define width (max 1 (rect-w inner)))
  (define height (max 1 (rect-h inner)))
  (and (completion-state? cs)
       (completion-state-open? cs)
       (pair? (completion-state-candidates cs))
       (values (layout-completion-document
                (completion-state-candidates cs)
                (completion-state-index cs)
                width height
                (completion-state-scroll-start cs))
               cs
               inner
               theme)))

(define (draw-completion-content! grid w theme)
  (define-values (doc cs inner _)
    (completion-document-for w theme))
  (when doc
    (define x (rect-x inner))
    (define y (rect-y inner))
    (define lines (completion-document-lines doc))
    (define faces (completion-document-faces doc))
    (for ([line (in-list lines)] [face-role (in-list faces)] [r (in-naturals)])
      (define face (theme-face theme face-role))
      (define row (+ y r))
      (for ([ch (in-string line)] [c (in-naturals)])
        (grid-set! grid row (+ x c) (cons ch face))))))

(define (draw-window! grid st w)
  (define theme (ui-state-theme st))
  (define focused? (equal? (window-id w) (ui-state-focus-id st)))
  (define frame-role (or (window-face w) 'window-border))
  (define frame-face
    (if focused?
        (theme-face theme 'accent)
        (theme-face theme frame-role)))
  (clear-rect! grid (window-rect w))
  (draw-window-border! grid w frame-face)
  (case (window-kind w)
    [(completion) (draw-completion-content! grid w theme)]
    [else (void)]))

(define (window-draw-order windows)
  (map cdr
       (sort
        (for/list ([w (in-list windows)] [i (in-naturals)])
          (cons i w))
        (λ (a b)
          (define wa (cdr a)) (define wb (cdr b))
          (cond
            [(< (window-depth wa) (window-depth wb)) #t]
            [(> (window-depth wa) (window-depth wb)) #f]
            [else (< (car a) (car b))])))))

(define (window-covered? windows row col)
  (for/or ([w (in-list windows)])
    (and (window-visible? w)
         (rect-contains? (window-rect w) col row))))

(define (window-terminal-point->screen-point w row col)
  (define r (window-rect w))
  (cursor (- row (rect-y r)) (- col (rect-x r)) #t))

(define (completion-focus-cursor st w)
  (define theme (ui-state-theme st))
  (define-values (doc cs inner _) (completion-document-for w theme))
  (and doc
       (let* ([content-row (completion-document-cursor-row doc)]
              [row (+ (rect-y inner) content-row)]
              [col (rect-x inner)])
         (cursor row col #t))))

(define (compose-windows st base)
  (define ws (ui-state-windows st))
  (define all-windows (window-state-windows ws))
  (define overlays
    (filter (λ (w) (and (window-visible? w)
                        (not (eq? (window-kind w) 'input))))
            all-windows))
  (cond
    [(null? overlays) base]
    [else
     (define grid (screen->grid base))
     (for ([w (in-list (window-draw-order overlays))])
       (draw-window! grid st w))
     (define focused-id (ui-state-focus-id st))
     (define focused-w
       (and focused-id (window-state-ref ws focused-id)))
     (define cursors
       (cond
         [(and focused-w (eq? (window-kind focused-w) 'input))
          (filter (λ (c)
                    (not (window-covered? overlays
                                          (cursor-row c)
                                          (cursor-column c))))
                  (screen-cursors base))]
         [else
          (define fc
            (and focused-w
                 (eq? (window-kind focused-w) 'completion)
                 (window-visible? focused-w)
                 (completion-focus-cursor st focused-w)))
          (if fc (list fc) '())]))
     (grid->screen grid cursors (screen-regions base))]))

(define (ui-render st ctx)
  (compose-windows st (render-input-screen st ctx)))
