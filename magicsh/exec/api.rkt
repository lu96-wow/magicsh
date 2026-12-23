#lang racket

;;; magicsh/exec/api.rkt
;;;
;;; Internal aggregate API for host tests/embedders.  The REPL session installs
;;; the curated surface from exec/user-api.rkt instead of re-exporting every
;;; raw config-env/snapshot/runtime accessor here.  Racket control flow
;;; (if/let/lambda/apply/...) comes from racket/base.

(require "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/snapshot.rkt"
         "../env/diff.rkt"
         "../env/runtime.rkt"
         "../syntax/quote.rkt"
         "computation.rkt"
         "env-ops.rkt"
         "forms.rkt"
         "inspect.rkt"
         "parse.rkt"
         "run.rkt")

(provide
 (all-from-out "../env/config.rkt")
 (all-from-out "../env/command-spec.rkt")
 (all-from-out "../env/snapshot.rkt")
 (all-from-out "../env/diff.rkt")
 (all-from-out "../env/runtime.rkt")
 (all-from-out "../syntax/quote.rkt")
 (all-from-out "computation.rkt")
 (all-from-out "env-ops.rkt")
 (all-from-out "forms.rkt")
 (all-from-out "inspect.rkt")
 (all-from-out "parse.rkt")
 (all-from-out "run.rkt"))
