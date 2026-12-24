#lang racket

;;; magicsh/ui/core/state.rkt - core immutable UI state (pure)
;;;
;;; Display structure:
;;;   ui-state
;;;     input   : live input-view (editor/prompt/mode/workspace)
;;;     stack   : bottom-stack (all input-time state windows; tiled vertically
;;;               in layers, layers may split horizontally)
;;;     notices / running? / theme   (notices projected by ui/apps/notices.rkt)
;;;
;;; There is only one kind of state window: bottom window.  A window is a
;;; unified view + infinite edit world (window.rkt).  Core state is generic and
;;; application-agnostic: completion/docs/etc. are installed as bottom windows
;;; by their application modules.
;;;
;;; Bottom stack height is reserved from the input view via
;;; input-view-set-bottom-dock, so input and bottom stack tile without overlap.

(require racket/list
         "../../settings.rkt"
         "../render/geometry.rkt"
         "input-view.rkt"
         "window.rkt"
         "stack.rkt"
         "history.rkt")

(provide
 (struct-out ui-state)
 make-ui-state
 ui-state-input
 ui-state-notices
 ui-state-running?
 ui-state-theme
 ui-state-stack
 ui-state-key-prefix
 ui-state-set-key-prefix
 ui-state-history
 ui-state-set-history
 ui-state-with-settings
 ui-state-layout
 ui-state-focus-id
 ui-state-focus-window
 ui-state-set-input
 ui-state-set-notices
 ui-state-set-running
 ui-state-set-theme
 ui-state-set-stack
 ui-state-set-focus
 ui-state-clear-notices
 ui-state-resize
 ui-state-set-input-view-text
 ui-state-set-mode
 ui-state-reset-input
 ui-state-toggle-mode
 ui-state-sync-layout
 ui-state-add-bottom-window
 ui-state-add-bottom-layer
 ui-state-split-window
 ui-state-remove-window
 ui-state-remove-layer
 ui-state-update-window
 ui-state-set-window-text
 ui-state-set-window-visible
 ui-state-set-window-weight
 ui-state-set-layer-height
 ui-state-set-layer-sizing)

;; key-prefix : #f | 'c-x | 'c-w
;; history    : ui-history (session-only, never persisted)
(struct ui-state
  (input notices running? theme stack key-prefix history settings)
  #:transparent)

;; ── construction / layout sync ────────────────────────────────────────

(define (layout-state st)
  (define iv0 (ui-state-input st))
  (define usable (input-view-usable-rect iv0))
  (define raw (layout-bottom-stack (ui-state-stack st) usable))
  (define dock-h (bottom-layout-total-height raw))
  (define iv1 (input-view-set-bottom-dock iv0 dock-h))
  ;; A bottom dock pushes the live input upward.  Keep the pushed-up top row
  ;; as the new anchor so closing any panel (completion/docs/notices/generic)
  ;; shrinks the dock without snapping the input back down to stale rows.
  (define iv2
    (if (positive? dock-h)
        (let ([top (input-layout-top-row (layout-input iv1))]
              [anchor (input-view-anchor-row iv1)])
          (if (< top anchor)
              (input-view-set-anchor iv1 top (input-view-anchor-col iv1))
              iv1))
        iv1))
  (struct-copy ui-state st [input iv2]))

(define (make-ui-state input
                       [notices '()]
                       [running? #f]
                       [theme (hash)]
                       [stack #f]
                       [history (ui-history-empty)]
                       #:settings [settings default-settings])
  (unless (input-view? input)
    (error 'make-ui-state "expected input-view, got: ~s" input))
  (define stack*
    (cond
      [(not stack) empty-bottom-stack]
      [(bottom-stack? stack) stack]
      [else (error 'make-ui-state "expected bottom-stack or #f, got: ~s" stack)]))
  (layout-state (ui-state input notices (and running? #t) theme stack* #f history
                          settings)))

(define (ui-state-layout st)
  (define iv (ui-state-input st))
  (define raw (layout-bottom-stack (ui-state-stack st)
                                   (input-view-usable-rect iv)))
  (struct-copy bottom-layout raw
               [input-rect (input-view-window-rect iv)]))

(define (ui-state-set-input st v)
  (unless (input-view? v)
    (error 'ui-state-set-input "expected input-view, got: ~s" v))
  (layout-state (struct-copy ui-state st [input v])))

(define (ui-state-set-stack st stack)
  (unless (bottom-stack? stack)
    (error 'ui-state-set-stack "expected bottom-stack, got: ~s" stack))
  (layout-state (struct-copy ui-state st [stack stack])))

(define (ui-state-focus-id st)
  (bottom-stack-focus-id (ui-state-stack st)))

(define (ui-state-focus-window st)
  (bottom-stack-focus-window (ui-state-stack st)))

(define (ui-state-set-focus st id)
  (define stack* (bottom-stack-set-focus (ui-state-stack st) id))
  (if (eq? stack* (ui-state-stack st))
      st
      (struct-copy ui-state st [stack stack*])))

(define (ui-state-set-notices st v) (struct-copy ui-state st [notices v]))
(define (ui-state-set-running st v)
  (struct-copy ui-state st [running? (and v #t)]))
(define (ui-state-set-theme st v) (struct-copy ui-state st [theme v]))
(define (ui-state-set-key-prefix st prefix)
  (struct-copy ui-state st [key-prefix prefix]))
(define (ui-state-set-history st v)
  (struct-copy ui-state st [history v]))
(define (ui-state-with-settings st settings)
  (unless (app-settings? settings)
    (error 'ui-state-with-settings "expected app-settings, got: ~s" settings))
  (layout-state (struct-copy ui-state st [settings settings])))

(define (ui-state-sync-layout st)
  (layout-state st))

;; ── bottom stack/window state API ─────────────────────────────────────

(define (ui-state-add-bottom-layer st layer #:position [position 'top])
  (ui-state-set-stack st (bottom-stack-add-layer (ui-state-stack st) layer
                                                 #:position position)))

(define (ui-state-add-bottom-window st w
                                    #:position [position 'top]
                                    #:height [height #f]
                                    #:height-ratio [height-ratio #f]
                                    #:min-height [min-height #f]
                                    #:max-height [max-height #f]
                                    #:weight [weight 1])
  (define layer
    (make-bottom-layer (window-id w) (list w)
                       #:height height
                       #:height-ratio height-ratio
                       #:min-height min-height
                       #:max-height max-height
                       #:weights (list weight)))
  (ui-state-add-bottom-layer st layer #:position position))

(define (ui-state-split-window st target-id new-window
                               #:side [side 'right]
                               #:weight [weight 1])
  (ui-state-set-stack
   st (bottom-stack-split-window (ui-state-stack st) target-id new-window
                                 #:side side #:weight weight)))

(define (ui-state-remove-window st id)
  (ui-state-set-stack st (bottom-stack-remove-window (ui-state-stack st) id)))

(define (ui-state-remove-layer st layer-id)
  (ui-state-set-stack st (bottom-stack-remove-layer (ui-state-stack st) layer-id)))

(define (ui-state-update-window st id f)
  (ui-state-set-stack st (bottom-stack-update-window (ui-state-stack st) id f)))

(define (ui-state-set-window-text st id text)
  (ui-state-update-window st id (λ (w) (window-set-text w text))))

(define (ui-state-set-window-visible st id visible?)
  (ui-state-update-window st id (λ (w) (window-set-visible w visible?))))

(define (ui-state-set-window-weight st id weight)
  (ui-state-set-stack
   st (bottom-stack-set-window-weight (ui-state-stack st) id weight)))

(define (ui-state-set-layer-height st layer-id height)
  (ui-state-set-stack
   st (bottom-stack-set-layer-height (ui-state-stack st) layer-id height)))

(define (ui-state-set-layer-sizing st layer-id
                                   #:height [height #f]
                                   #:height-ratio [height-ratio #f]
                                   #:min-height [min-height #f]
                                   #:max-height [max-height #f])
  (ui-state-set-stack
   st (bottom-stack-set-layer-sizing
       (ui-state-stack st) layer-id
       #:height height
       #:height-ratio height-ratio
       #:min-height min-height
       #:max-height max-height)))

;; ── pure REPL UI registers ────────────────────────────────────────────

(define (ui-state-clear-notices st)
  (ui-state-set-notices st '()))

(define (ui-state-resize st rows cols)
  (define iv* (input-view-resize (ui-state-input st) rows cols))
  (layout-state (struct-copy ui-state st [input iv*])))

(define (ui-state-set-input-view-text st text)
  (ui-state-set-input st (input-view-set-text (ui-state-input st) text)))

(define (ui-state-set-mode st mode locked?)
  (ui-state-set-input st (input-view-set-mode (ui-state-input st) mode locked?)))

(define (ui-state-reset-input st)
  (ui-state-set-input st (input-view-reset (ui-state-input st))))

;; Ctrl+T / mode-toggle semantics: shell -> locked repl; any repl -> shell.
(define (ui-state-toggle-mode st)
  (define iv (ui-state-input st))
  (if (eq? (input-view-mode iv) 'repl)
      (ui-state-set-input st (input-view-set-mode iv 'shell #f))
      (ui-state-set-input st (input-view-set-mode iv 'repl #t))))
