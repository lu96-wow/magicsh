#lang racket

;;; rebuild/magicsh/os/linux/fd.rkt - Linux fd and pipe helpers
;;;
;;; Responsibility: fd flags, pipe2(O_CLOEXEC), close, and tty checks.
;;; Process spawning and job control live in process.rkt / exec/foreground.rkt.

(require ffi/unsafe
         ffi/unsafe/port
         "ffi.rkt")

(provide
 O_RDONLY O_WRONLY O_RDWR O_CREAT O_TRUNC O_APPEND O_CLOEXEC
 pipe-cloexec close-fd tty-fd? fd->port)

(define pipe2 (libc-fn 'pipe2 (_fun _pointer _int -> _int)))
(define close-sys (libc-fn 'close (_fun _int -> _int)))
(define isatty (libc-fn 'isatty (_fun _int -> _int)))

(define O_RDONLY 0)
(define O_WRONLY 1)
(define O_RDWR 2)
(define O_CREAT #o100)
(define O_TRUNC #o1000)
(define O_APPEND #o2000)
(define O_CLOEXEC #o2000000)

(define (pipe-cloexec)
  (define buf (make-bytes 8 0))
  (unless (zero? (pipe2 buf O_CLOEXEC))
    (error 'pipe-cloexec "pipe2 failed"))
  (values (u32-le-ref buf 0) (u32-le-ref buf 4)))

(define (close-fd fd)
  (when (and (integer? fd) (>= fd 0))
    (with-handlers ([exn? void])
      (close-sys fd)))
  (void))

(define (tty-fd? fd) (not (zero? (isatty fd))))

;; Bridge an OS fd to a Racket file-stream port.  Used only by the shell
;; pipeline engine for builtin<->external fd plumbing.
(define (fd->port fd mode)
  (unsafe-file-descriptor->port fd #f mode))
