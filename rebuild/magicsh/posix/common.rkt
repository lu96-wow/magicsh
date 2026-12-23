#lang racket

;;; rebuild/magicsh/posix/common.rkt
;;;
;;; Small shared helpers for builtin handler modules: IO error writes,
;;; special-builtin failure status, and shell variable name regexes.

(require "../env/runtime.rkt"
         "../exec/context.rkt"
         "../exec/io.rkt"
         "../exec/control.rkt")

(provide
 write-out
 write-err
 special-fail
 readonly-error-message
 name=value-rx
 name-only-rx)

(define name=value-rx #px"^([A-Za-z_][A-Za-z0-9_]*)=(.*)$")
(define name-only-rx #px"^[A-Za-z_][A-Za-z0-9_]*$")

(define (write-out ctx v)
  (io-write (sh-ctx-io ctx) v))

(define (write-err ctx v)
  (io-write-err (sh-ctx-io ctx) v))

;; POSIX special-builtin error semantics: a non-interactive shell exits with
;; the special-builtin error status; an interactive shell reports the normal
;; status and continues.
(define (special-fail ctx posix-code [normal-code posix-code])
  (if (runtime-env-interactive? (sh-ctx-runtime ctx))
      (values ctx normal-code)
      (raise (shell-exit (format "special builtin error (~a)" posix-code)
                         (current-continuation-marks)
                         posix-code
                         ctx))))

(define (readonly-error-message e cmd)
  (format "~a: ~a\n" cmd (exn-message e)))
