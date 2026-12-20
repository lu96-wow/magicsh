#lang racket

;;; magicsh/ui/core/window.rkt - unified view + infinite edit world (pure)
;;;
;;; Every bottom window uses the same kernel value: an editor-state (unbounded
;;; document + selections + keymap/hooks) plus view offsets (top-line /
;;; left-column).  Geometry is not stored on a window: the bottom stack layout
;;; computes window rects from layer/window constraints.
;;;
;;; Applications own what a window displays by editing its document/meta; the
;;; core only manages view scrolling, layout, focus and generic rendering hints.

(require racket/list
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../../editor/commands.rkt"
         "../../editor/edit.rkt"
         "../render/geometry.rkt")

(provide
 (struct-out window)
 make-window
 window-text window-lines window-line-count
 window-content-rect
 window-can-focus?
 window-set-editor window-set-text window-set-lines
 window-set-point window-set-selections window-insert-text
 window-set-top-line window-set-left-column window-scroll
 window-clamp-view window-ensure-cursor-visible
 window-cursor-position
 window-set-visible window-set-focusable window-set-show-cursor
 window-set-preferred-height
 window-set-borders window-set-face window-set-meta window-set-meta-key)

;; View + edit world:
;;   editor           : editor-state (infinite document + selections + keymap)
;;   top-line         : first visible logical document line
;;   left-column      : first visible display/char column of each line
;;   visible?         : participates in layout/rendering
;;   focusable?       : may take focus
;;   show-cursor?     : when focused, draw the window's editor cursor
;;   preferred-height : #f | positive integer outer rows (auto stack-layer height)
;;   borders/face     : thin frame decoration
;;   meta             : application payload (e.g. completion-state, line-faces)
(struct window
  (id kind editor top-line left-column
      visible? focusable? show-cursor? preferred-height borders face meta)
  #:transparent)

(define valid-border-sides '(up right down left))

(define (make-window id kind
                     #:editor [editor (default-editor)]
                     #:text [text #f]
                     #:top-line [top-line 0]
                     #:left-column [left-column 0]
                     #:visible? [visible? #t]
                     #:focusable? [focusable? #t]
                     #:show-cursor? [show-cursor? #t]
                     #:preferred-height [preferred-height #f]
                     #:borders [borders '()]
                     #:face [face 'window-border]
                     #:meta [meta (hash)])
  (unless (symbol? id)
    (error 'make-window "window id must be a symbol: ~s" id))
  (when (eq? id 'input)
    (error 'make-window "window id 'input is reserved for the live input area"))
  (unless (symbol? kind)
    (error 'make-window "window kind must be a symbol: ~s" kind))
  (unless (editor-state? editor)
    (error 'make-window "expected editor-state, got: ~s" editor))
  (unless (and (exact-nonnegative-integer? top-line)
               (exact-nonnegative-integer? left-column))
    (error 'make-window "top-line/left-column must be nonnegative integers"))
  (unless (or (not preferred-height)
              (and (exact-positive-integer? preferred-height)))
    (error 'make-window "preferred-height must be #f or positive integer: ~s"
           preferred-height))
  (unless (list? borders)
    (error 'make-window "borders must be a list: ~s" borders))
  (for ([b (in-list borders)])
    (unless (memq b valid-border-sides)
      (error 'make-window "unknown border side: ~s" b)))
  (unless (hash? meta)
    (error 'make-window "meta must be a hash: ~s" meta))
  (define ed* (if (string? text) (editor-set-text editor text) editor))
  (window id kind ed*
          (max 0 top-line) (max 0 left-column)
          (and visible? #t) (and focusable? #t) (and show-cursor? #t)
          preferred-height borders face meta))

;; ── view/edit accessors ───────────────────────────────────────────────

(define (window-text w) (editor-text (window-editor w)))
(define (window-lines w) (document-lines (editor-document (window-editor w))))
(define (window-line-count w) (document-line-count (editor-document (window-editor w))))

(define (window-content-rect w outer-rect)
  (define b (window-borders w))
  (rect-inset outer-rect
              (if (memq 'up b) 1 0)
              (if (memq 'right b) 1 0)
              (if (memq 'down b) 1 0)
              (if (memq 'left b) 1 0)))

;; Effective focusability: a hidden window can never take focus.
(define (window-can-focus? w)
  (and (window? w) (window-visible? w) (window-focusable? w)))

;; ── immutable update helpers ──────────────────────────────────────────

(define (window-set-editor w editor)
  (unless (editor-state? editor)
    (error 'window-set-editor "expected editor-state, got: ~s" editor))
  (struct-copy window w [editor editor]))

(define (window-set-text w text)
  (unless (string? text) (error 'window-set-text "expected string"))
  (window-set-editor w (editor-set-text (window-editor w) text)))

(define (window-set-lines w lines)
  (unless (and (list? lines) (andmap string? lines))
    (error 'window-set-lines "expected list of strings"))
  (window-set-text w (string-join (if (null? lines) '("") lines) "\n")))

(define (window-set-point w line col)
  (define doc (editor-document (window-editor w)))
  (define l (max 0 (min line (sub1 (document-line-count doc)))))
  (define c (max 0 (min col (document-line-length doc l))))
  (window-set-editor
   w
   (editor-set-selections (window-editor w)
                          (selections-one (caret (make-point l c))))))

(define (window-set-selections w ss)
  (window-set-editor w (editor-set-selections (window-editor w) ss)))

(define (window-insert-text w text)
  (unless (string? text) (error 'window-insert-text "expected string"))
  (window-set-editor w (editor-insert (window-editor w) text)))

(define (window-set-top-line w n)
  (define max-line (max 0 (sub1 (window-line-count w))))
  (struct-copy window w [top-line (max 0 (min (exact-round n) max-line))]))

(define (window-set-left-column w n)
  (struct-copy window w [left-column (max 0 (exact-round n))]))

;; Scroll the viewport (does not move document cursor).  View offsets are
;; clamped to valid ranges so rows below the document are never requested.
(define (window-scroll w dlines [dcols 0])
  (define max-line (max 0 (sub1 (window-line-count w))))
  (struct-copy window w
               [top-line (max 0 (min (+ (window-top-line w) (exact-round dlines))
                                     max-line))]
               [left-column (max 0 (+ (window-left-column w)
                                      (exact-round dcols)))]))

(define (window-clamp-view w visible-height)
  (define h (max 1 visible-height))
  (define max-top (max 0 (- (window-line-count w) h)))
  (struct-copy window w [top-line (max 0 (min (window-top-line w) max-top))]))

(define (window-cursor-position w)
  (define ed (window-editor w))
  (define p (selection-point (editor-primary ed)))
  (values (point-line p) (point-column p)))

;; Keep the document cursor inside a viewport of height/width.  Used when an
;; application moves/updates its own window cursor; core view scrolling itself
;; never edits the document.
(define (window-ensure-cursor-visible w height [width #f])
  (define h (max 1 height))
  (define-values (line col) (window-cursor-position w))
  (define max-top (max 0 (- (window-line-count w) h)))
  (define top
    (cond
      [(< line (window-top-line w)) line]
      [(>= line (+ (window-top-line w) h)) (- line h -1)]
      [else (window-top-line w)]))
  (define left
    (cond
      [(not width) (window-left-column w)]
      [else
       (define cw (max 1 width))
       (cond
         [(< col (window-left-column w)) col]
         [(>= col (+ (window-left-column w) cw)) (- col cw -1)]
         [else (window-left-column w)])]))
  (struct-copy window w
               [top-line (max 0 (min top max-top))]
               [left-column (max 0 left)]))

;; ── window properties ─────────────────────────────────────────────────

(define (window-set-visible w visible?)
  (struct-copy window w [visible? (and visible? #t)]))
(define (window-set-focusable w focusable?)
  (struct-copy window w [focusable? (and focusable? #t)]))
(define (window-set-show-cursor w show-cursor?)
  (struct-copy window w [show-cursor? (and show-cursor? #t)]))
(define (window-set-preferred-height w h)
  (unless (or (not h) (and (exact-positive-integer? h)))
    (error 'window-set-preferred-height
           "expected #f or positive integer, got: ~s" h))
  (struct-copy window w [preferred-height h]))
(define (window-set-borders w borders)
  (for ([b (in-list borders)])
    (unless (memq b valid-border-sides)
      (error 'window-set-borders "unknown border side: ~s" b)))
  (struct-copy window w [borders borders]))
(define (window-set-face w face)
  (struct-copy window w [face face]))
(define (window-set-meta w meta)
  (unless (hash? meta) (error 'window-set-meta "expected hash"))
  (struct-copy window w [meta meta]))
(define (window-set-meta-key w key value)
  (struct-copy window w [meta (hash-set (window-meta w) key value)]))
