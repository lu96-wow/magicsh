#lang racket

;;; rebuild/magicsh/ui/default-view.rkt
;;;
;;; Default pure renderer for the REPL UI.  It turns ui-state + ui-context into
;;; a screen; no terminal IO and no ANSI bytes are produced here.  Geometry
;;; comes from the input-view workspace, so resizing is an explicit state API
;;; call (ui-resize) before rendering.

(require racket/list
         (only-in tui/base-char/screen/width char-width)
         "state.rkt"
         "context.rkt"
         "input-view.rkt"
         "display-profile.rkt"
         "styled.rkt"
         "geometry.rkt"
         "workspace.rkt"
         "viewport.rkt"
         "panel.rkt"
         "panels.rkt"
         "theme.rkt")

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

(define (notices-panel st width height)
  (define lines (ui-state-notices st))
  (cond
    [(null? lines) #f]
    [else
     (define visible (take-right lines (min (length lines) (max 1 (quotient height 4)))))
     (define text-w (apply max (map string-length visible)))
     (define pw (max 3 (min width (+ 2 text-w))))
     (define ph (max 3 (min height (+ 2 (length visible)))))
     (define rect* (rect 0 (max 0 (- height ph)) pw ph))
     (define content (plain-lines->screen visible (max 1 (- pw 2)) (max 1 (- ph 2))))
     (make-panel 'notices rect* #:deep 5 #:borders '(up right down left)
                 #:content content)]))

(define (panel-specs-for st ctx)
  (define profile (ui-context-profile ctx))
  (append
   (display-profile-panels profile)
   (if (ui-state-show-help? st) (list (help-panel-spec)) '())
   (if (ui-state-config-diff st) (list (config-diff-panel-spec)) '())))

(define (ui-render st ctx)
  (define iv (ui-state-input st))
  (define-values (rows cols) (input-view-terminal-size iv))
  (define base (render-input-screen st ctx))
  (define pctx (panel-ctx ctx st cols rows
                          (ui-state-notices st)
                          (ui-state-config-diff st)))
  (define converted
    (for/list ([spec (in-list (panel-specs-for st ctx))])
      (panel-spec->panel spec pctx rows cols)))
  (define np (notices-panel st cols rows))
  (define panels (if np (cons np converted) converted))
  (if (null? panels)
      base
      (compose-panels base panels)))
