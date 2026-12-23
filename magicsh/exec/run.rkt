#lang racket

;;; magicsh/exec/run.rkt
;;;
;;; Explicit s-expression execution helpers.  `sh-run` runs a computation (or
;;; shell source string) through the active session hook, synchronizing the
;;; caller's config-env/runtime-env; it never auto-executes a bare computation
;;; value.  `sh-run/string` captures stdout while routing stderr to the active
;;; error port, matching normal execution IO rules.

(require racket/port
         "session-hook.rkt"
         "io.rkt"
         "computation.rkt")

(provide
 sh-run
 sh-run/string
 sh-run/capture)

;; Run a computation or source string and return its integer status.
(define (sh-run spec)
  (call-session-hook spec))

;; Run a computation or source string, capturing command stdout into a string.
;; Both builtin and external output are captured through the io capability
;; (the default host bridges subprocess stdout/stderr into io callbacks).
(define (sh-run/string spec)
  (define out (open-output-string))
  (define io (io-ports (open-input-string "") out (current-error-port)))
  (call-session-hook spec #:io io)
  (get-output-string out))

;; Run a computation/source while capturing stdout and stderr separately.
;; Returns (values status stdout stderr); state changes still thread through
;; the active session hook like sh-run.
(define (sh-run/capture spec)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define status (call-session-hook spec #:io io))
  (values status (get-output-string out) (get-output-string err)))
