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
         "env-ops.rkt"
         "forms.rkt"
         "inspect.rkt"
         "parse.rkt"
         "run.rkt")

(provide
 (all-from-out "../env/config.rkt")
 (all-from-out "../env/command-spec.rkt")
 (all-from-out "computation.rkt")
 (all-from-out "env-ops.rkt")
 (all-from-out "forms.rkt")
 (all-from-out "inspect.rkt")
 (all-from-out "parse.rkt")
 (all-from-out "run.rkt"))
