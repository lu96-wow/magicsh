#lang racket

;;; rebuild/magicsh/ui/workspace.rkt - input-time workspace geometry
;;;
;;; Coordinate frames (all 0-based):
;;;   * terminal visible screen: (rows, cols), physical main screen only
;;;   * usable-rect: physical screen area owned by magicsh shell UI
;;;   * input-window-rect: area available to the live input view (after dock
;;;     reserve/bottom panels), in absolute terminal coordinates
;;;   * viewport rect is supplied relative to the usable window; translate to
;;;     physical screen with workspace-viewport-screen-rect
;;;   * live anchor may be queried relative to input window (abs) or usable
;;;     window (rel)
;;;
;;; magicsh does not model command output/history: after a foreground command,
;;; DSR provides a fresh live anchor on the terminal main screen.

(require "geometry.rkt")

(provide
 (struct-out workspace)
 (struct-out rect) ; re-export for callers of workspace APIs
 make-workspace
 workspace-terminal-size
 workspace-usable-rect
 workspace-input-window-rect
 workspace-available-size
 workspace-live-anchor-abs
 workspace-live-anchor-rel
 workspace-viewport-screen-rect
 workspace-usable-rel->abs)

(struct workspace
  (terminal-rows terminal-cols usable-rect input-window-rect)
  #:transparent)

(define (make-workspace rows cols
                        #:reserve [reserve 0]
                        #:usable-rect [usable #f]
                        #:input-window-rect [input-window #f])
  (unless (and (exact-positive-integer? rows)
               (exact-positive-integer? cols)
               (exact-nonnegative-integer? reserve)
               (< reserve rows))
    (error 'make-workspace "invalid terminal size/reserve"))
  (define usable*
    (or usable (rect 0 0 cols rows)))
  (unless (and (<= 0 (rect-x usable*))
               (<= 0 (rect-y usable*))
               (<= (rect-right usable*) cols)
               (<= (rect-bottom usable*) rows))
    (error 'make-workspace "usable-rect must lie within terminal"))
  (define input*
    (or input-window
        (rect (rect-x usable*)
              (rect-y usable*)
              (rect-w usable*)
              (- (rect-h usable*) reserve))))
  (unless (and (> (rect-w input*) 0) (> (rect-h input*) 0))
    (error 'make-workspace "input window is empty"))
  (workspace rows cols usable* input*))

(define (workspace-terminal-size ws)
  (values (workspace-terminal-rows ws) (workspace-terminal-cols ws)))

(define (workspace-available-size ws)
  (define r (workspace-input-window-rect ws))
  (values (rect-w r) (rect-h r)))

;; local coords are relative to input-window top-left
(define (workspace-live-anchor-abs ws local-row local-col)
  (define r (workspace-input-window-rect ws))
  (values (+ (rect-y r) local-row)
          (+ (rect-x r) local-col)))

;; relative to usable window top-left
(define (workspace-live-anchor-rel ws local-row local-col)
  (define u (workspace-usable-rect ws))
  (define-values (ar ac) (workspace-live-anchor-abs ws local-row local-col))
  (values (- ar (rect-y u)) (- ac (rect-x u))))

(define (workspace-usable-rel->abs ws row col)
  (define u (workspace-usable-rect ws))
  (values (+ (rect-y u) row) (+ (rect-x u) col)))

;; viewport rect is relative to the usable window
(define (workspace-viewport-screen-rect ws vp-rel-rect)
  (define u (workspace-usable-rect ws))
  (rect (+ (rect-x u) (rect-x vp-rel-rect))
        (+ (rect-y u) (rect-y vp-rel-rect))
        (rect-w vp-rel-rect)
        (rect-h vp-rel-rect)))
