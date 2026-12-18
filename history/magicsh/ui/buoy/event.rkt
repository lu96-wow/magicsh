#lang racket

;;; magicsh - pure buoy event forwarding to the editor state machine

(require (only-in tui resize-event? resize-event-rows resize-event-cols)
         "../../editor/command.rkt"
         "../../editor/dispatch.rkt"
         "state.rkt")

(provide buoy-dispatch-event)

(define (buoy-dispatch-event b ev)
  (define tr (editor-dispatch-event (buoy-editor b) ev (buoy-input-mode b)))
  (define b1 (buoy-set-editor b (transition-state tr)))
  (define b2
    (if (resize-event? ev)
        (buoy-resize b1 (resize-event-rows ev) (resize-event-cols ev))
        b1))
  (values b2 tr))
