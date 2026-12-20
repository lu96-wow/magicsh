#lang racket

;;; rebuild/magicsh/ui/viewport.rkt - virtual viewports over styled logical lines
;;;
;;; Responsibility:
;;;   * logical styled-line -> visual rows (vrow) via clip or wrap
;;;   * project vrow to screen runs (display-column coordinates, whole wide chars)
;;;   * expose viewport vrows relative to the input window (top-line/top-segment,
;;;     left-column, width/height, mode)
;;;   * pure: no terminal IO and no face-to-ANSI conversion here

(require racket/list
         (only-in tui/base-char/screen/width char-width)
         "styled.rkt"
         "geometry.rkt")

(provide
 (struct-out vrow)
 (struct-out viewport)
 make-viewport
 wrap-segments
 all-vrows
 viewport-vrows
 project-vrow project-vrows viewport-rows
 line-cursor-position)

;; vrow-line + display-column interval [start-column, end-column) within line
(struct vrow (line start-column end-column) #:transparent)

;; lines: vectorof styled-line
;; top-line/top-segment: logical/visual start in wrap mode
;; left-column: horizontal display-column offset in clip mode
;; mode: 'clip | 'wrap
(struct viewport
  (lines top-line top-segment left-column width height mode)
  #:transparent)

(define (make-viewport lines top-line top-segment left-column
                       width height mode)
  (unless (and (vector? lines) (andmap styled-line? (vector->list lines)))
    (error 'make-viewport "lines must be a vector of styled-line"))
  (unless (and (exact-positive-integer? width) (>= height 0)
               (memq mode '(clip wrap)))
    (error 'make-viewport "invalid viewport geometry/mode"))
  (viewport lines (max 0 top-line) (max 0 top-segment)
            (max 0 left-column) width height mode))

;; wrap-segments: display-column intervals of a line wrapped to width.
;; A line always has at least one segment; empty line -> (0 . 0).
(define (wrap-segments str width)
  (unless (exact-positive-integer? width)
    (error 'wrap-segments "width must be positive"))
  (define n (string-length str))
  (if (zero? n)
      (list (cons 0 0))
      (let loop ([i 0] [abs-col 0] [row-start 0] [col 0] [closed '()])
        (cond
          [(>= i n)
           (reverse (cons (cons row-start abs-col) closed))]
          [else
           (define ch (string-ref str i))
           (define w (char-width ch))
           (define wrap?
             (and (> w 0)
                  (or (and (> col 0) (> (+ col w) width))
                      (>= col width))))
           (cond
             [wrap?
              (loop (add1 i) (+ abs-col w) abs-col w
                    (cons (cons row-start abs-col) closed))]
             [else
              (loop (add1 i) (+ abs-col w) row-start (+ col w) closed)])]))))

;; All vrows for all logical lines in a given width/mode (no top offset).
(define (all-vrows lines width mode)
  (unless (memq mode '(clip wrap))
    (error 'all-vrows "mode must be clip or wrap"))
  (define out '())
  (for ([line (in-vector lines)] [i (in-naturals)])
    (case mode
      [(wrap)
       (for ([seg (in-list (wrap-segments (styled-line-text line) width))])
         (set! out (cons (vrow i (car seg) (cdr seg)) out)))]
      [(clip)
       (set! out (cons (vrow i 0 width) out))]))
  (list->vector (reverse out)))

(define (viewport-vrows vp)
  (define lines (viewport-lines vp))
  (define width (viewport-width vp))
  (define height (viewport-height vp))
  (define mode (viewport-mode vp))
  (case mode
    [(clip)
     (for/vector ([r (in-range height)])
       (define li (+ (viewport-top-line vp) r))
       (if (< li (vector-length lines))
           (vrow li (viewport-left-column vp)
                 (+ (viewport-left-column vp) width))
           #f))]
    [(wrap)
     (define out (make-vector height #f))
     (let loop ([li (viewport-top-line vp)]
                [seg (viewport-top-segment vp)]
                [r 0])
       (cond
         [(or (>= r height) (>= li (vector-length lines))) out]
         [else
          (define text (styled-line-text (vector-ref lines li)))
          (define segs (wrap-segments text width))
          (let inner ([s seg] [rr r])
            (cond
              [(or (>= s (length segs)) (>= rr height))
               (loop (add1 li) 0 rr)]
              [else
               (define p (list-ref segs s))
               (vector-set! out rr (vrow li (car p) (cdr p)))
               (inner (add1 s) (add1 rr))]))]))
     out]))

;; project one vrow from logical lines to runs (local columns 0..width-1)
(define (project-vrow lines vrow width)
  (cond
    [(not vrow) '()]
    [else
     (define li (vrow-line vrow))
     (cond
       [(>= li (vector-length lines)) '()]
       [else
        (define line (vector-ref lines li))
        (define text (styled-line-text line))
        (define start (vrow-start-column vrow))
        (define end (vrow-end-column vrow))
        (define n (string-length text))
        ;; Build runs directly while scanning the line once; avoids the
        ;; intermediate per-cell list allocation and second pass.
        (define runs-rev '())
        (define cur-start #f)
        (define cur-face #f)
        (define cur-chars '())
        (define cur-w 0)
        (define (flush!)
          (when cur-start
            (set! runs-rev
                  (cons (run cur-start (list->string (reverse cur-chars)) cur-face)
                        runs-rev))
            (set! cur-start #f)
            (set! cur-chars '())
            (set! cur-w 0)))
        (let loop ([i 0] [col 0])
          (cond
            [(or (>= i n) (>= col end))
             (flush!)
             (reverse runs-rev)]
            [else
             (define ch (string-ref text i))
             (define w (char-width ch))
             (define local (- col start))
             (when (and (> w 0)
                        (>= col start)
                        (<= (+ col w) end)
                        (>= local 0)
                        (< local width)
                        (<= (+ local w) width))
               (define fc (styled-line-face line i))
               (cond
                 [(and cur-start
                       (equal? fc cur-face)
                       (= (+ cur-start cur-w) local))
                  (set! cur-chars (cons ch cur-chars))
                  (set! cur-w (+ cur-w w))]
                 [else
                  (flush!)
                  (set! cur-start local)
                  (set! cur-face fc)
                  (set! cur-chars (list ch))
                  (set! cur-w w)]))
             (loop (add1 i) (+ col w))]))])]))

(define (projected-cells->runs cells)
  (let loop ([cells cells] [start #f] [face #f] [width 0]
             [chars '()] [acc '()])
    (cond
      [(null? cells)
       (reverse (if start
                    (cons (run start (list->string (reverse chars)) face) acc)
                    acc))]
      [else
       (define sc (car (car cells)))
       (define ch (cadr (car cells)))
       (define fc (caddr (car cells)))
       (define cw (char-width ch))
       (cond
         [(and start (equal? fc face) (= (+ start width) sc))
          (loop (cdr cells) start face (+ width cw) (cons ch chars) acc)]
         [else
          (loop (cdr cells) sc fc cw (list ch)
                (if start
                    (cons (run start (list->string (reverse chars)) face) acc)
                    acc))])])))

(define (project-vrows lines vrows width)
  (for/vector ([vr (in-vector vrows)])
    (project-vrow lines vr width)))

(define (viewport-rows vp)
  (project-vrows (viewport-lines vp) (viewport-vrows vp) (viewport-width vp)))

;; cursor position in wrapped visual coordinates for a logical line/char index
(define (line-cursor-position text width char-col)
  (unless (exact-positive-integer? width)
    (error 'line-cursor-position "width must be positive"))
  (define n (string-length text))
  (define cc (max 0 (min char-col n)))
  (let loop ([i 0] [r 0] [col 0])
    (cond
      [(>= i cc)
       (if (>= col width)
           (values (add1 r) 0)
           (values r col))]
      [else
       (define ch (string-ref text i))
       (define w (char-width ch))
       (define wrap?
         (and (> w 0)
              (or (and (> col 0) (> (+ col w) width))
                  (>= col width))))
       (define r* (if wrap? (add1 r) r))
       (define col* (if wrap? 0 col))
       (loop (add1 i) r* (+ col* w))])))
