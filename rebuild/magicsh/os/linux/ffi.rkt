#lang racket

;;; rebuild/magicsh/os/linux/ffi.rkt - shared Linux libc FFI helpers
;;;
;;; Responsibility: load the process libc and provide only generic FFI
;;; plumbing shared by the Linux OS modules (termios, fd, process, signal).
;;; No shell/UI policy or mutable state lives here.

(require ffi/unsafe)

(provide
 libc
 libc-fn
 u32-le-ref)

(define libc (ffi-lib #f))

(define (libc-fn name type)
  (get-ffi-obj name libc type))

(define (u32-le-ref bv off)
  (+ (bytes-ref bv off)
     (* 256 (bytes-ref bv (+ off 1)))
     (* 65536 (bytes-ref bv (+ off 2)))
     (* 16777216 (bytes-ref bv (+ off 3)))))
