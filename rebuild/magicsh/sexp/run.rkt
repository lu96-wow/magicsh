#lang racket

;;; rebuild/magicsh/sexp/run.rkt
;;;
;;; Explicit s-expression execution helpers.  `sh-run` runs a computation (or
;;; shell source string) through the active session hook, synchronizing the
;;; caller's config-env/runtime-env; it never auto-executes a bare computation
;;; value.

(require racket/port
         "../exec/session-hook.rkt"
         "../exec/io.rkt"
         "../exec/computation.rkt")

(provide
 sh-run
 sh-run/string)

;; Run a computation or source string and return its integer status.
(define (sh-run spec)
  (call-session-hook spec))

;; Run a computation or source string, capturing command stdout into a string.
;; Both builtin and external output are captured through the io capability
;; (the default host bridges subprocess stdout/stderr into io callbacks).
(define (sh-run/string spec)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (call-session-hook spec #:io io)
  (get-output-string out))
