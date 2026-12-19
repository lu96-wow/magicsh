#lang racket

;;; rebuild/magicsh/exec/api.rkt
;;;
;;; Public aggregate API available to s-expression shell code and to the
;;; sh-def compiler.  Racket control flow (if/let/lambda/apply/...) comes from
;;; racket/base; this module supplies shell computation constructors and the
;;; pure configuration operations.

(require "../env/config.rkt"
         "../env/command-spec.rkt"
         "computation.rkt"
         "forms.rkt"
         "run.rkt")

(provide
 (all-from-out "../env/config.rkt")
 (all-from-out "../env/command-spec.rkt")
 (all-from-out "computation.rkt")
 (all-from-out "forms.rkt")
 (all-from-out "run.rkt"))
