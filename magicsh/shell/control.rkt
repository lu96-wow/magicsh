#lang racket

;;; magicsh - shared shell runtime conditions/parameters
;;;
;;; Shell control conditions shared by builtins, exec, and s-exp evaluator
;;; without a module cycle.

(provide
 (struct-out shell-exit)
 current-shell-status)

(struct shell-exit exn:fail (code) #:transparent)

(define current-shell-status (make-parameter 0))
