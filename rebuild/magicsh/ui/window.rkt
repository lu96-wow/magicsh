#lang racket

;;; rebuild/magicsh/ui/window.rkt - logical multi-window state (pure)
;;;
;;; A window is an immutable logical surface: identity + kind + geometry +
;;; stacking/visibility/focus flags + optional content payload.  Geometry is
;;; stored in terminal coordinates (0-based x=col, y=row); rendering and focus
;;; hit-testing are pure functions over these values.
;;;
;;; window-state owns the ordered window list and the focused window id.
;;; Higher `depth` wins hit-testing/occlusion; equal depth uses list order
;;; (later window is above).  Focus only ever settles on a visible + focusable
;;; window; hiding/removing the focused window falls back deterministically.

(require "geometry.rkt")

(provide
 (struct-out window)
 make-window
 window-content-rect
 window-can-focus?
 window-set-rect window-set-visible window-set-focusable
 window-set-content window-set-borders window-set-depth
 (struct-out window-state)
 make-window-state empty-window-state
 window-state-ref window-state-ids window-state-visible
 window-state-add window-state-remove window-state-update
 window-state-set-focus window-state-focus-window
 window-state-normalize-focus)

(struct window
  (id          ; symbol (unique identity)
   kind        ; symbol (e.g. 'input | 'completion)
   rect        ; rect: outer frame in terminal coords
   depth       ; integer: higher is above
   visible?    ; boolean
   focusable?  ; boolean
   borders     ; listof 'up | 'right | 'down | 'left
   face        ; semantic border face role | face | #f
   content     ; opaque window payload (e.g. completion-state)
   meta)       ; hash
  #:transparent)

(define valid-border-sides '(up right down left))

(define (make-window id kind rect
                     #:depth [depth 0]
                     #:visible? [visible? #t]
                     #:focusable? [focusable? #t]
                     #:borders [borders '()]
                     #:face [face #f]
                     #:content [content #f]
                     #:meta [meta (hash)])
  (unless (symbol? id)
    (error 'make-window "window id must be a symbol: ~s" id))
  (unless (symbol? kind)
    (error 'make-window "window kind must be a symbol: ~s" kind))
  (unless (rect? rect)
    (error 'make-window "expected rect, got: ~s" rect))
  (unless (exact-integer? depth)
    (error 'make-window "depth must be an integer: ~s" depth))
  (unless (list? borders)
    (error 'make-window "borders must be a list: ~s" borders))
  (for ([b (in-list borders)])
    (unless (memq b valid-border-sides)
      (error 'make-window "unknown border side: ~s" b)))
  (unless (hash? meta)
    (error 'make-window "meta must be a hash: ~s" meta))
  (window id kind rect depth (and visible? #t) (and focusable? #t)
          borders face content meta))

(define (window-content-rect w)
  (define b (window-borders w))
  (rect-inset (window-rect w)
              (if (memq 'up b) 1 0)
              (if (memq 'right b) 1 0)
              (if (memq 'down b) 1 0)
              (if (memq 'left b) 1 0)))

;; Effective focusability: a hidden window can never take focus.
(define (window-can-focus? w)
  (and (window? w) (window-visible? w) (window-focusable? w)))

(define (window-set-rect w rect)
  (unless (rect? rect) (error 'window-set-rect "expected rect"))
  (struct-copy window w [rect rect]))
(define (window-set-visible w visible?)
  (struct-copy window w [visible? (and visible? #t)]))
(define (window-set-focusable w focusable?)
  (struct-copy window w [focusable? (and focusable? #t)]))
(define (window-set-content w content)
  (struct-copy window w [content content]))
(define (window-set-borders w borders)
  (struct-copy window w [borders borders]))
(define (window-set-depth w depth)
  (struct-copy window w [depth depth]))

;; ── window state ──────────────────────────────────────────────────────

(struct window-state
  (windows       ; listof window (ascending draw order for equal depth)
   focus)        ; window-id | #f
  #:transparent)

(define empty-window-state (window-state '() #f))

(define (normalize-focus windows focus)
  (define focused (and focus (for/first ([w (in-list windows)]
                                         #:when (equal? (window-id w) focus))
                              w)))
  (cond
    [(and focused (window-can-focus? focused)) focus]
    [else
     (define fallback
       (for/first ([w (in-list windows)] #:when (window-can-focus? w)) w))
     (and fallback (window-id fallback))]))

(define (make-window-state windows [focus #f])
  (unless (list? windows)
    (error 'make-window-state "windows must be a list"))
  (for ([w (in-list windows)])
    (unless (window? w)
      (error 'make-window-state "expected window, got: ~s" w)))
  (define ids (map window-id windows))
  (unless (= (length ids) (length (remove-duplicates ids)))
    (error 'make-window-state "duplicate window id"))
  (window-state windows (normalize-focus windows focus)))

(define (window-state-normalize-focus ws)
  (define f (normalize-focus (window-state-windows ws)
                             (window-state-focus ws)))
  (if (equal? f (window-state-focus ws))
      ws
      (struct-copy window-state ws [focus f])))

(define (window-state-ref ws id)
  (for/first ([w (in-list (window-state-windows ws))]
              #:when (equal? (window-id w) id))
    w))

(define (window-state-ids ws)
  (map window-id (window-state-windows ws)))

(define (window-state-visible ws)
  (filter window-visible? (window-state-windows ws)))

(define (window-state-add ws w)
  (unless (window? w) (error 'window-state-add "expected window"))
  (when (window-state-ref ws (window-id w))
    (error 'window-state-add "duplicate window id: ~a" (window-id w)))
  (define ws* (struct-copy window-state ws
                           [windows (append (window-state-windows ws) (list w))]))
  (window-state-normalize-focus ws*))

(define (window-state-remove ws id)
  (define ws*
    (struct-copy window-state ws
                 [windows (for/list ([w (in-list (window-state-windows ws))]
                                     #:unless (equal? (window-id w) id))
                            w)]))
  (window-state-normalize-focus ws*))

;; f : window -> window
(define (window-state-update ws id f)
  (define changed? #f)
  (define windows*
    (for/list ([w (in-list (window-state-windows ws))])
      (if (equal? (window-id w) id)
          (begin (set! changed? #t) (f w))
          w)))
  (if changed?
      (window-state-normalize-focus
       (struct-copy window-state ws [windows windows*]))
      ws))

;; Focus only changes to an existing visible + focusable window.  Invalid
;; requests are a no-op so callers can safely probe hidden windows.
(define (window-state-set-focus ws id)
  (define w (and id (window-state-ref ws id)))
  (cond
    [(and w (window-can-focus? w))
     (if (equal? id (window-state-focus ws))
         ws
         (struct-copy window-state ws [focus id]))]
    [else ws]))

(define (window-state-focus-window ws)
  (define id (window-state-focus ws))
  (and id (window-state-ref ws id)))
