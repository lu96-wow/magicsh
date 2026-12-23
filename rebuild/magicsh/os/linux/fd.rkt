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
 pipe-cloexec close-fd tty-fd? fd->port
 dup-fd-from dup2-fd!
 call-with-process-umask)

(define pipe2 (libc-fn 'pipe2 (_fun _pointer _int -> _int)))
(define close-sys (libc-fn 'close (_fun _int -> _int)))
(define isatty (libc-fn 'isatty (_fun _int -> _int)))
(define umask-sys (libc-fn 'umask (_fun _int -> _int)))
(define fcntl-sys (libc-fn 'fcntl (_fun _int _int _int -> _int)))
(define dup2-sys (libc-fn 'dup2 (_fun _int _int -> _int)))

(define O_RDONLY 0)
(define O_WRONLY 1)
(define O_RDWR 2)
(define O_CREAT #o100)
(define O_TRUNC #o1000)
(define O_APPEND #o2000)
(define O_CLOEXEC #o2000000)
(define F_DUPFD_CLOEXEC 1030)

(define (dup-fd-from fd min-fd)
  (define r (fcntl-sys fd F_DUPFD_CLOEXEC min-fd))
  (if (< r 0)
      (error 'dup-fd-from "fcntl(F_DUPFD_CLOEXEC) failed for fd ~a" fd)
      r))

(define (dup2-fd! oldfd newfd)
  (unless (>= (dup2-sys oldfd newfd) 0)
    (error 'dup2-fd! "dup2(~a, ~a) failed" oldfd newfd)))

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

;; Temporarily apply a process umask around a spawn so child processes inherit
;; the shell's runtime umask (POSIX umask is a child process attribute).
(define (call-with-process-umask mask thunk)
  (define old (umask-sys mask))
  (dynamic-wind
    void
    thunk
    (λ () (umask-sys old))))

;; Bridge an OS fd to a Racket file-stream port.  Used only by the shell
;; pipeline engine for builtin<->external fd plumbing.
(define (fd->port fd mode)
  (unsafe-file-descriptor->port fd #f mode))
