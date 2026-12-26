#lang racket

;;; magicsh/exec/subshell.rkt
;;;
;;; Shared POSIX subshell boundary for `( ... )` compounds and `$( ... )`
;;; command substitution.  The shell evaluator is synchronous and shares one
;;; process, so an isolated shell frame is modelled by an explicit context
;;; transformation rather than fork():
;;;   * non-ignored traps are reset to default on entry (ignored traps stay)
;;;   * `exit` terminates only the isolated frame, not the outer shell
;;;   * an EXIT trap defined inside the frame runs when the frame finishes
;;; The caller decides whether/how to restore parent state.

(require "context.rkt"
         "control.rkt"
         "../posix/state.rkt"
         "../posix/builtins/trap.rkt")

(provide
 reset-subshell-traps
 make-subshell-entry-ctx
 run-subshell-body)

;; POSIX: a subshell inherits ignored traps, while caught traps reset to
;; default.  The trap table stores user actions; only "" means ignore.
(define (reset-subshell-traps rt)
  (define old (runtime-env-traps rt))
  (define kept
    (for/hash ([(cond action) (in-hash old)]
               #:when (string=? action ""))
      (values cond action)))
  (runtime-env-with-traps rt kept))

(define (make-subshell-entry-ctx ctx)
  (define rt (sh-ctx-runtime ctx))
  (sh-ctx-with-runtime ctx (reset-subshell-traps rt)))

;; Run THUNK with an entry context whose traps were reset.  THUNK returns
;; (values ctx' status).  Returns (values ctx-final status) after catching a
;; sub-shell `exit` and running a locally defined EXIT trap.
(define (run-subshell-body parent-ctx thunk)
  (define entry (make-subshell-entry-ctx parent-ctx))
  (define-values (child-ctx status)
    (with-handlers
        ([shell-exit?
          (λ (e)
            (values (shell-exit-ctx e) (shell-exit-code e)))])
      (thunk entry)))
  (with-handlers
      ([shell-exit?
        (λ (e)
          (values (shell-exit-ctx e) (shell-exit-code e)))])
    (define ctx-after-trap (run-exit-trap child-ctx status))
    (values (sh-ctx-with-status ctx-after-trap status) status)))
