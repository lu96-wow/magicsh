#lang racket

;;; magicsh - composable command IO capability
;;;
;;; Responsibility: decouple commands (builtins and user commands) from ambient
;;; Racket ports.  A command receives an io value with read/write/write-err/
;;; close operations.  Redirections and pipelines compose these endpoints;
;;; tests inject memory ports; the terminal runner supplies real ports.
;;;
;;; User-facing convenience adapters:
;;;   (io-input-lambda io)  -> thunk returning next chunk or eof
;;;   (io-output-lambda io) -> procedure accepting string/bytes

(require racket/port)

(provide
 (struct-out io)
 io-read io-write io-write-err io-flush io-close io-terminal?
 io-null io-ports
 io-input-lambda io-output-lambda
 io-write-value!)

(struct io
  (read-fn write-fn err-fn flush-fn close-fn is-terminal)
  #:transparent)

(define (io-read i) ((io-read-fn i)))
(define (io-write i v) ((io-write-fn i) v))
(define (io-write-err i v) ((io-err-fn i) v))
(define (io-flush i) ((io-flush-fn i)))
(define (io-close i) ((io-close-fn i)))
(define (io-terminal? i) (and (io-is-terminal i) #t))

(define (io-write-value! port v)
  (cond
    [(bytes? v) (write-bytes v port)]
    [(string? v) (write-string v port)]
    [(char? v) (write-char v port)]
    [else (write-string (format "~a" v) port)])
  (void))

(define (io-null)
  (io (λ () eof)
      (λ (v) (void))
      (λ (v) (void))
      (λ () (void))
      (λ () (void))
      #f))

(define (io-ports in out err
                  [is-terminal #f]
                  [close-ports? #f])
  (io (λ ()
        (if in (read-bytes 65536 in) eof))
      (λ (v) (when out (io-write-value! out v)))
      (λ (v)
        (cond
          [err (io-write-value! err v)]
          [out (io-write-value! out v)]))
      (λ ()
        (for ([p (in-list (list out err))])
          (when (output-port? p)
            (with-handlers ([exn? void]) (flush-output p)))))
      (λ ()
        (when close-ports?
          (for ([p (in-list (list in out err))])
            (when (port? p)
              (with-handlers ([exn? void])
                (cond
                  [(input-port? p) (close-input-port p)]
                  [(output-port? p) (close-output-port p)]))))))
      is-terminal))

(define (io-input-lambda i)
  (λ () (io-read i)))

(define (io-output-lambda i)
  (λ (v) (io-write i v)))
