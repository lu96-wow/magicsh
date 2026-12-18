#lang racket

;;; magicsh - public s-expression shell API
;;;
;;; Aggregate module required by the s-exp REPL environment.  Shell
;;; computations are first-class values; sh-bind is a macro over explicit
;;; context threading and control flow uses Racket itself.

(require "../command.rkt"
         "../registry.rkt"
         "../context.rkt"
         "../exec/computation.rkt"
         "../exec/transform.rkt"
         "status.rkt"
         "forms.rkt"
         "redirect.rkt"
         "run.rkt"
         "job-api.rkt")

(provide
 (all-from-out "../command.rkt")
 (all-from-out "../registry.rkt")
 (all-from-out "../context.rkt")
 (all-from-out "../exec/computation.rkt")
 program->computation source->computation
 (all-from-out "status.rkt")
 (all-from-out "forms.rkt")
 (all-from-out "redirect.rkt")
 (all-from-out "run.rkt")
 (all-from-out "job-api.rkt"))
