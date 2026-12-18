#lang racket

;;; magicsh - shared shell runtime conditions/parameters
;;;
;;; Shell control conditions shared by builtins, exec, and s-exp evaluator
;;; without a module cycle.

(provide
 (struct-out shell-exit)
 (struct-out shell-break)
 (struct-out shell-continue)
 (struct-out shell-return)
 raise-break! raise-continue! raise-return!
 current-shell-status
 current-loop-depth current-return-depth
 current-source-executor)

(struct shell-exit exn:fail (code) #:transparent)
;; Control-flow exceptions carry the shell state snapshot at the point of the
;; jump so an immutable-state loop can resume with prior mutations intact.
(struct shell-break exn:fail (levels state) #:transparent)
(struct shell-continue exn:fail (levels state) #:transparent)
(struct shell-return exn:fail (code state) #:transparent)

(define (raise-break! levels st)
  (raise (shell-break (format "break ~a" levels)
                      (current-continuation-marks)
                      levels
                      st)))

(define (raise-continue! levels st)
  (raise (shell-continue (format "continue ~a" levels)
                         (current-continuation-marks)
                         levels
                         st)))

(define (raise-return! code st)
  (raise (shell-return (format "return ~a" code)
                       (current-continuation-marks)
                       code
                       st)))

(define current-shell-status (make-parameter 0))
(define current-loop-depth (make-parameter 0))
(define current-return-depth (make-parameter 0))
;; Set by shell/exec/program.rkt: (source state io) -> (values state status)
(define current-source-executor (make-parameter #f))
