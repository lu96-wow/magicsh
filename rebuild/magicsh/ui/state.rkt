#lang racket

;;; rebuild/magicsh/ui/state.rkt
;;;
;;; Core immutable UI state and pure state operations that do not need host
;;; capabilities.  The live input view owns the editor document, selection,
;;; prompt, input mode and workspace geometry; ui-state adds REPL-level UI
;;; registers (notices, theme) and the logical multi-window state.
;;;
;;; windows is a window-state value: an ordered list of logical windows plus
;;; the focused window id.  The input window is the live input view; the
;;; completion window carries completion-state as its content and is docked at
;;; the bottom of the terminal.

(require "geometry.rkt"
         "input-view.rkt"
         "window.rkt"
         "focus.rkt"
         "completion.rkt")

(provide
 (struct-out ui-state)
 make-ui-state
 ui-state-input
 ui-state-notices
 ui-state-running?
 ui-state-theme
 ui-state-windows
 ui-state-completion
 ui-state-focus-id
 ui-state-focus-window
 ui-state-set-input
 ui-state-set-notices
 ui-state-set-running
 ui-state-set-theme
 ui-state-set-windows
 ui-state-set-focus
 ui-state-set-completion
 ui-state-sync-windows
 ui-state-clear-notices
 ui-state-resize
 ui-state-set-input-view-text
 ui-state-set-mode
 ui-state-reset-input
 ui-state-toggle-mode)

(struct ui-state
  (input                 ; input-view: editor + prompt + geometry + mode
   notices               ; listof string
   running?              ; boolean
   theme                 ; hash role -> face/token
   windows)              ; window-state: logical windows + focused window id
  #:transparent)

(define (windows->completion cs-windows)
  (define w (window-state-ref cs-windows 'completion))
  (define c (and w (window-content w)))
  (if (completion-state? c) c empty-completion-state))

(define (default-windows iv)
  (define input-win
    (make-window 'input 'input (input-view-window-rect iv)
                 #:depth 0 #:visible? #t #:focusable? #t))
  (define completion-win
    (make-window 'completion 'completion
                 (completion-window-frame iv empty-completion-state)
                 #:depth 10 #:visible? #f #:focusable? #t
                 #:borders '(up right down left)
                 #:face 'window-border
                 #:content empty-completion-state))
  (make-window-state (list input-win completion-win) 'input))

;; The completion document is a bottom-docked tiled window.  Its outer height
;; is reserved from the input window above it (input-view-set-bottom-dock), so
;; input and completion rects never overlap.  Opening the dock moves the
;; logical bottom of the input area upward; controller emits scroll-up! when
;; that changes layout-input's scroll-origin so terminal history is pushed up
;; rather than overwritten.
(define (completion-window-frame iv cs)
  (define usable (input-view-usable-rect iv))
  (define open? (and (completion-state-open? cs)
                     (pair? (completion-state-candidates cs))))
  (define count (length (completion-state-candidates cs)))
  (define r (completion-window-rect (rect-bottom usable) (rect-w usable)
                                    open? count))
  (rect (+ (rect-x usable) (rect-x r))
        (rect-y r)
        (rect-w r)
        (rect-h r)))

(define (layout-state st cs)
  (define iv0 (ui-state-input st))
  (define comp-rect (completion-window-frame iv0 cs))
  (define open? (and (completion-state-open? cs)
                     (pair? (completion-state-candidates cs))))
  (define dock-h (if open? (rect-h comp-rect) 0))
  (define iv1 (input-view-set-bottom-dock iv0 dock-h))
  (define input-rect (input-view-window-rect iv1))
  (define ws0 (ui-state-windows st))
  (define ws1
    (window-state-update ws0 'input (λ (w) (window-set-rect w input-rect))))
  (define ws2
    (window-state-update
     ws1 'completion
     (λ (w)
       (window-set-rect
        (window-set-visible (window-set-content w cs) (and open? #t))
        comp-rect))))
  (struct-copy ui-state st
               [input iv1]
               [windows (window-state-normalize-focus ws2)]))

(define (make-ui-state input
                       [notices '()]
                       [running? #f]
                       [theme (hash)]
                       [windows #f])
  (unless (input-view? input)
    (error 'make-ui-state "expected input-view, got: ~s" input))
  (define ws
    (cond
      [(not windows) (default-windows input)]
      [(window-state? windows) windows]
      [(and (list? windows) (null? windows)) (default-windows input)]
      [else (error 'make-ui-state "expected window-state or #f, got: ~s" windows)]))
  (layout-state (ui-state input notices (and running? #t) theme ws)
                (windows->completion ws)))

(define (ui-state-set-input st v)
  (unless (input-view? v)
    (error 'ui-state-set-input "expected input-view, got: ~s" v))
  (define cs (ui-state-completion st))
  (layout-state (struct-copy ui-state st [input v]) cs))

(define (ui-state-set-windows st windows)
  (unless (window-state? windows)
    (error 'ui-state-set-windows "expected window-state, got: ~s" windows))
  (struct-copy ui-state st [windows (window-state-normalize-focus windows)]))

(define (ui-state-focus-id st)
  (window-state-focus (ui-state-windows st)))

(define (ui-state-focus-window st)
  (window-state-focus-window (ui-state-windows st)))

(define (ui-state-set-focus st id)
  (ui-state-set-windows
   st (window-state-set-focus (ui-state-windows st) id)))

(define (ui-state-completion st)
  (windows->completion (ui-state-windows st)))

(define (ui-state-set-notices st v) (struct-copy ui-state st [notices v]))
(define (ui-state-set-running st v)
  (struct-copy ui-state st [running? (and v #t)]))
(define (ui-state-set-theme st v) (struct-copy ui-state st [theme v]))

;; Install completion content, re-tile input/completion geometry, and let
;; window focus normalization fall back to input if completion closes while
;; focused.
(define (ui-state-set-completion st cs)
  (unless (completion-state? cs)
    (error 'ui-state-set-completion "expected completion-state, got: ~s" cs))
  (layout-state st cs))

(define (ui-state-sync-windows st)
  (layout-state st (ui-state-completion st)))

;; ── pure REPL UI registers ────────────────────────────────────────────

(define (ui-state-clear-notices st)
  (ui-state-set-notices st '()))

(define (ui-state-resize st rows cols)
  (define iv* (input-view-resize (ui-state-input st) rows cols))
  (ui-state-sync-windows (struct-copy ui-state st [input iv*])))

(define (ui-state-set-input-view-text st text)
  (ui-state-set-input st (input-view-set-text (ui-state-input st) text)))

(define (ui-state-set-mode st mode locked?)
  (ui-state-set-input st (input-view-set-mode (ui-state-input st) mode locked?)))

(define (ui-state-reset-input st)
  (define st1 (ui-state-set-input st (input-view-reset (ui-state-input st))))
  (ui-state-set-completion st1 (completion-closed-state)))

;; Ctrl+T / mode-toggle semantics: shell -> locked sexp; any sexp -> shell.
(define (ui-state-toggle-mode st)
  (define iv (ui-state-input st))
  (if (eq? (input-view-mode iv) 'sexp)
      (ui-state-set-input st (input-view-set-mode iv 'shell #f))
      (ui-state-set-input st (input-view-set-mode iv 'sexp #t))))
