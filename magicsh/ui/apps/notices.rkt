#lang racket

;;; magicsh/ui/apps/notices.rkt - notices / error bottom window app
;;;
;;; Same application pattern as completion.rkt / docs.rkt:
;;;   * the lines live only in window.meta['notices] (single source of truth)
;;;   * this app projects them onto the unified bottom window editor:
;;;       window.editor document   = one notice per line
;;;       window.meta['notices]    = the projected lines
;;;       window.meta['line-faces] = 'notice / 'error per line
;;;       window.preferred-height  = capped by notices-max-rows
;;;   * the window is hidden by default and only becomes visible when there is
;;;     at least one notice/error line; closing it dismisses/clears notices
;;;
;;; Core state/stack/render know nothing about notices; the renderer only sees
;;; a generic bottom window with line faces.

(require racket/string
         "../core/state.rkt"
         "../core/window.rkt"
         "../core/stack.rkt")

(provide
 notices-window-id
 notices-layer-id
 notices-max-rows
 notices-faces
 notices-preferred-height
 ui-state-notices
 ui-state-set-notices
 ui-state-clear-notices
 ui-state-install-notices
 ui-state-sync-notices
 ui-notices-open?
 ui-notices-close)

(define notices-window-id 'notices)
(define notices-layer-id 'notices-layer)
(define notices-max-rows 6)
;; Responsive dock policy: shrink with terminal height (max 40% of rows),
;; never below one content row + borders, and never above preferred-height.
(define notices-height-ratio 0.4)
(define notices-min-height 3)

;; Classify a notice line for face selection.  Anything that smells like an
;; error/warning gets the 'error face; ordinary job notices use 'notice.
(define notices-error-needles
  (list "error" "failed" "failure" "exception" "warning" "broken"))

(define (notices-error-line? line)
  (define lower (string-downcase line))
  (for/or ([needle (in-list notices-error-needles)])
    (string-contains? lower needle)))

(define (notices-faces lines)
  (for/list ([line (in-list lines)])
    (if (notices-error-line? line) 'error 'notice)))

(define (notices-preferred-height lines)
  (+ 2 (max 1 (min (length lines) notices-max-rows))))

;; ── window projection ─────────────────────────────────────────────────

(define (notices-window-for w lines)
  (define text (if (null? lines) "" (string-join lines "\n")))
  (define count (length lines))
  ;; Show the newest lines when the notice list exceeds the visible rows.
  (define top-line (max 0 (- count notices-max-rows)))
  ;; Read-only content: never show a window cursor.
  (define w0 (window-set-show-cursor w #f))
  (define same-text? (string=? (window-text w0) text))
  (define w1 (if same-text? w0 (window-set-text w0 text)))
  (define w2 (window-set-top-line w1 top-line))
  (define w3 (window-set-left-column w2 0))
  (define w4 (window-set-visible w3 (pair? lines)))
  (define w5 (window-set-preferred-height
              w4 (notices-preferred-height lines)))
  (window-set-meta
   w5
   (hash-set (hash-set (window-meta w5) 'notices lines)
             'line-faces (notices-faces lines))))

(define (notices-default-window)
  (notices-window-for
   (make-window notices-window-id 'notices
                #:text ""
                #:top-line 0 #:left-column 0
                #:visible? #f #:focusable? #t #:show-cursor? #f
                #:preferred-height 3
                #:borders '(up right down left)
                #:face 'window-border
                #:meta (hash))
   '()))

(define (ui-state-notices st)
  (define w (bottom-stack-ref (ui-state-stack st) notices-window-id))
  (and w
       (let ([lines (hash-ref (window-meta w) 'notices '())])
         (if (list? lines) lines '()))))

(define (ui-state-install-notices st)
  (define stack (ui-state-stack st))
  (if (bottom-stack-ref stack notices-window-id)
      st
      (ui-state-set-stack
       st
       (bottom-stack-add-layer
        stack
        (make-bottom-layer notices-layer-id (list (notices-default-window))
                           #:height-ratio notices-height-ratio
                           #:min-height notices-min-height)
        #:position 'top))))

;; Project LINES into the notices window (the single write path).  Empty
;; lines hide the window again; the stack normalizer moves focus back to
;; input if the notices window happened to be focused.
(define (ui-state-sync-notices st lines)
  (define stack (ui-state-stack st))
  (define stack*
    (if (bottom-stack-ref stack notices-window-id)
        (bottom-stack-update-window stack notices-window-id
                                    (λ (w) (notices-window-for w lines)))
        (bottom-stack-add-layer
         stack
         (make-bottom-layer
          notices-layer-id
          (list (notices-window-for (notices-default-window) lines))
          #:height-ratio notices-height-ratio
          #:min-height notices-min-height)
         #:position 'top)))
  (ui-state-set-stack st stack*))

(define (ui-state-set-notices st lines)
  (unless (list? lines)
    (error 'ui-state-set-notices "expected list of strings, got: ~s" lines))
  (ui-state-sync-notices st lines))

(define (ui-state-clear-notices st)
  (ui-state-sync-notices st '()))

(define (ui-notices-open? st)
  (define w (bottom-stack-ref (ui-state-stack st) notices-window-id))
  (and w (window-visible? w) #t))

;; Generic close semantics for the notices window: dismiss/clear the current
;; notices so the window hides again.
(define (ui-notices-close st)
  (ui-state-clear-notices st))
