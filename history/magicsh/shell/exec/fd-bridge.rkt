#lang racket

;;; magicsh - fd/port bridging helpers for builtin stages and pipelines

(require "../../os/linux/fd.rkt")

(provide close-port/noerr write-fd-thread! drain-input-port!
         read-fd-port-reader bytes-reader)

(define (close-port/noerr p)
  (when (port? p)
    (with-handlers ([exn? void])
      (cond
        [(input-port? p) (close-input-port p)]
        [(output-port? p) (close-output-port p)]))))

(define (write-fd-thread! fd bytes)
  (thread
    (λ ()
      (with-handlers ([exn? void])
        (define p (fd->port fd '(write)))
        (write-bytes bytes p)
        (flush-output p)
        (close-output-port p)))))

(define (drain-input-port! p)
  (with-handlers ([exn? void])
    (let loop ()
      (define b (read-bytes 65536 p))
      (unless (eof-object? b) (loop)))))

(define (read-fd-port-reader p)
  (λ ()
    (read-bytes 65536 p)))

(define (bytes-reader bv)
  (define n (bytes-length bv))
  (define pos 0)
  (λ ()
    (if (>= pos n)
        eof
        (let ([end (min n (+ pos 65536))])
          (begin0 (subbytes bv pos end)
            (set! pos end))))))
