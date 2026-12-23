#lang racket

;;; magicsh/ui/render/default-view.rkt
;;;
;;; Default pure renderer for the REPL UI.  It turns ui-state + ui-context into
;;; a screen; no terminal IO and no ANSI bytes are produced here.
;;;
;;; Structure:
;;;   * input view rendered by input-view layout (tiled above bottom stack)
;;;   * every visible bottom window rendered generically from its unified
;;;     editor-state document + top-line/left-column view offsets
;;;   * focused window determines the primary cursor
;;;
;;; Completion/docs/etc are just bottom windows; core renderer knows nothing
;;; about their business semantics.  Optional meta['line-faces] supplies
;;; semantic face roles (or faces) per logical document line.

(require racket/list
         (only-in tui/base-char/screen/width char-width)
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../core/state.rkt"
         "../core/context.rkt"
         "../core/input-view.rkt"
         "geometry.rkt"
         "viewport.rkt"
         "../core/window.rkt"
         "../core/stack.rkt"
         "styled.rkt"
         "../profile/profile-view.rkt")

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

;; ── grid helpers ──────────────────────────────────────────────────────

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

(define (draw-window-border! grid rect borders frame-face)
  (define x (rect-x rect))
  (define y (rect-y rect))
  (define width (rect-w rect))
  (define height (rect-h rect))
  (define (put! row col ch)
    (when (>= row 0) (grid-set! grid row col (cons ch frame-face))))
  ;; Thin single-line box-drawing border (no dashed/dotted glyphs).
  (when (memq 'up borders)
    (for ([col (in-range x (+ x width))]) (put! y col #\─)))
  (when (memq 'down borders)
    (for ([col (in-range x (+ x width))]) (put! (+ y height -1) col #\─)))
  (when (memq 'left borders)
    (for ([row (in-range y (+ y height))]) (put! row x #\│)))
  (when (memq 'right borders)
    (for ([row (in-range y (+ y height))]) (put! row (+ x width -1) #\│)))
  (when (and (memq 'up borders) (memq 'left borders)) (put! y x #\┌))
  (when (and (memq 'up borders) (memq 'right borders))
    (put! y (+ x width -1) #\┐))
  (when (and (memq 'down borders) (memq 'left borders))
    (put! (+ y height -1) x #\└))
  (when (and (memq 'down borders) (memq 'right borders))
    (put! (+ y height -1) (+ x width -1) #\┘)))

(define (theme-face theme role)
  (theme-role-face theme role))

(define (resolve-face theme raw)
  (cond
    [(not raw) (theme-face theme 'default)]
    [(face? raw) raw]
    [(symbol? raw) (theme-face theme raw)]
    [else (theme-face theme 'default)]))

;; Clip a string by character start/offset and display width.  Trailing blanks
;; are not materialized as spaces unless a visible fill face (background,
;; reverse, underline) needs the full row width.
(define (clip-line str left-col width)
  (define w (max 0 width))
  (define n (string-length str))
  (define start (min (max 0 left-col) n))
  (let loop ([i start] [used 0] [acc '()])
    (cond
      [(>= i n) (list->string (reverse acc))]
      [else
       (define ch (string-ref str i))
       (define cw (char-width ch))
       (cond
         [(> (+ used cw) w) (list->string (reverse acc))]
         [else (loop (add1 i) (+ used cw) (cons ch acc))])])))

(define (face-visible-fill? face)
  (and (face? face)
       (or (face-bg face)
           (memq 'reverse (face-attrs face))
           (memq 'underline (face-attrs face)))))

(define (pad-line-to-width text width face)
  (if (face-visible-fill? face)
      (let ([used (for/sum ([ch (in-string text)]) (char-width ch))])
        (string-append text (make-string (max 0 (- width used)) #\space)))
      text))

(define (line-face-role meta line-index)
  (define raw (hash-ref meta 'line-faces '()))
  (cond
    [(vector? raw)
     (and (< line-index (vector-length raw)) (vector-ref raw line-index))]
    [(list? raw)
     (and (< line-index (length raw)) (list-ref raw line-index))]
    [else #f]))

(define (draw-window-content! grid w outer-rect theme)
  (define inner (window-content-rect w outer-rect))
  (define width (rect-w inner))
  (define height (rect-h inner))
  (when (and (> width 0) (> height 0))
    (define ed (window-editor w))
    (define doc (editor-document ed))
    (define lines (document-lines doc))
    (define top (window-top-line w))
    (define left (window-left-column w))
    (define meta (window-meta w))
    (define x0 (rect-x inner))
    (define x-limit (+ x0 width))
    (for ([r (in-range height)])
      (define li (+ top r))
      (when (< li (length lines))
        (define face (resolve-face theme (line-face-role meta li)))
        (define text (pad-line-to-width
                      (clip-line (list-ref lines li) left width)
                      width face))
        (define row (+ (rect-y inner) r))
        ;; The grid is one cell per display column.  A wide character occupies
        ;; its own cell plus a 'tail cell; writing by char index would make
        ;; overlapping runs and let wide doc text overwrite the window border.
        (let loop ([chars (string->list text)] [col x0])
          (cond
            [(null? chars) (void)]
            [(>= col x-limit) (void)]
            [else
             (define ch (car chars))
             (define cw (char-width ch))
             (cond
               [(zero? cw) (loop (cdr chars) col)]
               [(> (+ col cw) x-limit) (void)]
               [else
                (grid-set! grid row col (cons ch face))
                (when (= cw 2)
                  (grid-set! grid row (add1 col) 'tail))
                (loop (cdr chars) (+ col cw))])]))))))

(define (window-cursor-screen st w outer-rect)
  (cond
    [(not (window-show-cursor? w)) #f]
    [else
     (define inner (window-content-rect w outer-rect))
     (define-values (line col) (window-cursor-position w))
     (define top (window-top-line w))
     (define left (window-left-column w))
     (define local-row (- line top))
     (cond
       [(or (< local-row 0) (>= local-row (rect-h inner)))
        #f]
       [else
        (define li line)
        (define line-text
          (let* ([doc (editor-document (window-editor w))]
                 [lines (document-lines doc)])
            (if (< li (length lines)) (list-ref lines li) "")))
        (define n (string-length line-text))
        (define c0 (min (max 0 left) n))
        (define c1 (min (max c0 col) n))
        (define local-col
          (for/sum ([i (in-range c0 c1)])
            (char-width (string-ref line-text i))))
        (cond
          [(or (< local-col 0) (>= local-col (rect-w inner))) #f]
          [else
           (cursor (+ (rect-y inner) local-row)
                   (+ (rect-x inner) local-col)
                   #t)])])]))

(define (draw-bottom-window! grid st w rect)
  (define theme (ui-state-theme st))
  (define focused? (equal? (window-id w) (ui-state-focus-id st)))
  (define frame-face
    (if focused?
        (theme-face theme 'accent)
        (resolve-face theme (window-face w))))
  (clear-rect! grid rect)
  (draw-window-border! grid rect (window-borders w) frame-face)
  (draw-window-content! grid w rect theme))

(define (compose-bottom-stack st base)
  (define stack (ui-state-stack st))
  (define layout (ui-state-layout st))
  (define visible-windows
    (for/list ([w (in-list (bottom-stack-all-windows stack))]
               #:when (window-visible? w)
               #:do [(define r (bottom-layout-window-rect layout (window-id w)))]
               #:when r)
      (cons w r)))
  (cond
    [(null? visible-windows) base]
    [else
     (define grid (screen->grid base))
     (for ([wr (in-list visible-windows)])
       (draw-bottom-window! grid st (car wr) (cdr wr)))
     (define focus-id (ui-state-focus-id st))
     (define cursors
       (cond
         [(eq? focus-id 'input) (screen-cursors base)]
         [else
          (define hit
            (for/first ([wr (in-list visible-windows)]
                        #:when (equal? (window-id (car wr)) focus-id))
              wr))
          (define c (and hit (window-cursor-screen st (car hit) (cdr hit))))
          (if c (list c) '())]))
     (grid->screen grid cursors (screen-regions base))]))

(define (ui-render st ctx)
  (compose-bottom-stack st (render-input-screen st ctx)))
