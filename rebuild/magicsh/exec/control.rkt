#lang racket

;;; rebuild/magicsh/exec/control.rkt
;;;
;;; Shell control-flow conditions carrying the explicit execution context
;;; snapshot at the jump point.

(provide
 (struct-out shell-exit)
 (struct-out shell-break)
 (struct-out shell-continue)
 (struct-out shell-return)
 raise-break! raise-continue! raise-return!
 current-loop-depth current-return-depth
 current-errexit-suppressed?)

(struct shell-exit exn:fail (code ctx) #:transparent)
(struct shell-break exn:fail (levels ctx) #:transparent)
(struct shell-continue exn:fail (levels ctx) #:transparent)
(struct shell-return exn:fail (code ctx) #:transparent)

(define (raise-break! levels ctx)
  (raise (shell-break (format "break ~a" levels)
                      (current-continuation-marks)
                      levels
                      ctx)))

(define (raise-continue! levels ctx)
  (raise (shell-continue (format "continue ~a" levels)
                         (current-continuation-marks)
                         levels
                         ctx)))

(define (raise-return! code ctx)
  (raise (shell-return (format "return ~a" code)
                       (current-continuation-marks)
                       code
                       ctx)))

(define current-loop-depth (make-parameter 0))
(define current-return-depth (make-parameter 0))

;; Dynamic suppression for `set -e` errexit: conditions of if/while/until,
;; non-last AND-OR items, negated pipelines, and function/source bodies called
;; from those contexts must not terminate the shell on failure.
(define current-errexit-suppressed? (make-parameter #f))
