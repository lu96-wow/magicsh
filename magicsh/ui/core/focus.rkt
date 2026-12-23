#lang racket

;;; magicsh/ui/core/focus.rkt - pure focus order for input + bottom stack
;;;
;;; Focus targets are:
;;;   'input        the live input area
;;;   window-id     a visible + focusable bottom window
;;;
;;; Focus order is deterministic: input first, then bottom windows in stack
;;; order (layers top-to-bottom, windows left-to-right).  C-Up / C-Down cycle
;;; through this order; there is no mouse/directional focus switching.

(require "window.rkt"
         "stack.rkt")

(provide focus-order focus-cycle)

(define (focus-order stack layout)
  (define windows
    (for/list ([w (in-list (bottom-stack-all-windows stack))]
               #:when (window-can-focus? w)
               #:do [(define r (bottom-layout-window-rect layout (window-id w)))]
               #:when r)
      (window-id w)))
  (cons 'input windows))

;; Cycle through 'input + visible/focusable bottom windows by stack order.
(define (focus-cycle stack layout [step 1])
  (define ids (focus-order stack layout))
  (define cur (bottom-stack-focus stack))
  (define idx (or (for/first ([id (in-list ids)] [i (in-naturals)]
                              #:when (equal? id cur))
                    i)
                  0))
  (define n (length ids))
  (list-ref ids (modulo (+ idx step) n)))
