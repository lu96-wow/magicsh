#lang racket

;;; rebuild/magicsh/ui/surface.rkt
;;;
;;; Pure display surface protocol:
;;;   update : (state, event, surface-ctx) -> (values state' effects)
;;;   render : (state, size, surface-ctx) -> screen
;;;   layout : (state, size) -> workspace
;;;
;;; The host runtime owns terminal IO, event reading, raw/cooked handoff and
;;; signal waiting; the surface only transforms immutable state and returns
;;; semantic screens/effects.

(provide
 (struct-out surface)
 make-surface
 (struct-out surface-ctx)
 make-surface-ctx
 (struct-out surface-size))

(require "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "display-profile.rkt")

(struct surface (state update render layout) #:transparent)

(define (make-surface state update render layout)
  (unless (procedure? update)
    (error 'make-surface "update must be a procedure"))
  (unless (procedure? render)
    (error 'make-surface "render must be a procedure"))
  (unless (procedure? layout)
    (error 'make-surface "layout must be a procedure"))
  (surface state update render layout))

;; Read-only view of session environment for prompt/panels.  Surfaces never
;; mutate config-env/runtime-env; shell effects go through host effects.
(struct surface-ctx
  (config-env runtime-env racket-context profile)
  #:transparent)

(struct surface-size (rows cols) #:transparent)

(define (make-surface-ctx config-env runtime-env racket-context profile)
  (unless (config-env? config-env)
    (error 'make-surface-ctx "expected config-env"))
  (unless (runtime-env? runtime-env)
    (error 'make-surface-ctx "expected runtime-env"))
  (unless (racket-context? racket-context)
    (error 'make-surface-ctx "expected racket-context"))
  (unless (display-profile? profile)
    (error 'make-surface-ctx "expected display-profile"))
  (surface-ctx config-env runtime-env racket-context profile))
