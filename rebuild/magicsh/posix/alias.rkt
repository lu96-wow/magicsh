#lang racket

;;; rebuild/magicsh/posix/alias.rkt
;;;
;;; Runtime shell alias table stored in runtime-env's shell-state (not
;;; snapshotted).  The alias builtin manages it; command planning performs
;;; simple first-word alias expansion from this table.

(require "../env/runtime.rkt"
         "../env/shell-state.rkt")

(provide
 runtime-env-aliases
 runtime-env-alias-ref
 runtime-env-with-alias
 runtime-env-without-alias
 runtime-env-clear-aliases)

(define (runtime-env-aliases rt)
  (shell-state-aliases (runtime-env-shell-state rt)))

(define (runtime-env-alias-ref rt name)
  (hash-ref (runtime-env-aliases rt) name #f))

(define (runtime-env-with-aliases rt table)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-aliases (runtime-env-shell-state rt) table)))

(define (runtime-env-with-alias rt name value)
  (runtime-env-with-aliases
   rt
   (hash-set (runtime-env-aliases rt) name value)))

(define (runtime-env-without-alias rt name)
  (runtime-env-with-aliases
   rt
   (hash-remove (runtime-env-aliases rt) name)))

(define (runtime-env-clear-aliases rt)
  (runtime-env-with-aliases rt (hash)))
