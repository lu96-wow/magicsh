#lang racket

;;; rebuild/magicsh/exec/io.rkt
;;;
;;; Capability object for command IO.  Commands and UI actions do not touch
;;; ambient Racket ports directly; the runner/host supplies this value.

(provide
 (struct-out io)
 io-read io-write io-write-err io-flush io-close io-terminal?
 io-read-buffer io-read-line io-new-read-buffer
 io-null io-ports io-write-value!
 make-error-capturing-io
 error-text->lines)

(require racket/port
         racket/string)

(struct io
  (read-fn write-fn err-fn flush-fn close-fn is-terminal
   in-port out-port err-port fds read-buf)
  #:transparent)

(define (io-read i) ((io-read-fn i)))
(define (io-write i v) ((io-write-fn i) v))
(define (io-write-err i v) ((io-err-fn i) v))
(define (io-flush i) ((io-flush-fn i)))
(define (io-close i) ((io-close-fn i)))
(define (io-terminal? i) (and (io-is-terminal i) #t))

(define (io-new-read-buffer)
  (box #""))

(define (io-read-buffer i)
  (io-read-buf i))

;; Read one line (without the terminating newline) from the IO input stream.
;; Bytes read past the newline are kept in this IO's shared read buffer so
;; successive shell `read` builtins do not lose input.
(define (io-read-line i)
  (define buf (io-read-buffer i))
  (define (try-split b)
    (let loop ([idx 0])
      (cond
        [(>= idx (bytes-length b)) #f]
        [(= (bytes-ref b idx) 10) idx]
        [else (loop (add1 idx))])))
  (let loop ()
    (define b (unbox buf))
    (define nl (try-split b))
    (cond
      [nl
       (define line (subbytes b 0 nl))
       (set-box! buf (subbytes b (add1 nl)))
       (bytes->string/utf-8 line #\uFFFD)]
      [else
       (define chunk (io-read i))
       (cond
         [(eof-object? chunk)
          (if (zero? (bytes-length b))
              eof
              (begin
                (set-box! buf #"")
                (bytes->string/utf-8 b #\uFFFD)))]
         [else
          (define cb
            (cond
              [(bytes? chunk) chunk]
              [(string? chunk) (string->bytes/utf-8 chunk)]
              [else (string->bytes/utf-8 (format "~a" chunk))]))
          (set-box! buf (bytes-append b cb))
          (loop)])])))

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
      #f
      #f #f #f
      (hash)
      (io-new-read-buffer)))

(define (io-ports in out err
                  [is-terminal #f]
                  [close-ports? #f]
                  [fds (hash)])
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
      is-terminal
      in out err
      fds
      (io-new-read-buffer)))

;; Split captured stderr text into non-empty notice lines.
(define (error-text->lines s)
  (unless (string? s)
    (error 'error-text->lines "expected string, got: ~s" s))
  (filter (λ (line) (positive? (string-length (string-trim line))))
          (map (λ (line) (string-trim line "\r"))
               (string-split s "\n"))))

(define (io-value->string v)
  (cond
    [(string? v) v]
    [(bytes? v) (bytes->string/utf-8 v #\?)]
    [(char? v) (string v)]
    [else (format "~a" v)]))

;; Wrap an io capability so every error-channel write is both forwarded to the
;; original error sink and captured as text.  Returns (values io' read-lines)
;; where read-lines drains the buffer and splits it into non-empty lines.
;; Used by the foreground execution boundary to surface shell/exec errors in
;; the UI notices/error window without changing terminal stderr behavior.
(define (make-error-capturing-io base)
  (unless (io? base)
    (error 'make-error-capturing-io "expected io, got: ~s" base))
  (define chunks (box '()))
  (define sem (make-semaphore 1))
  (define (record! v)
    (call-with-semaphore
     sem
     (λ ()
       (set-box! chunks
                 (cons (io-value->string v) (unbox chunks))))))
  (define wrapped
    (struct-copy io base
                 [err-fn (λ (v)
                           (record! v)
                           ((io-err-fn base) v))]))
  (define (read-lines)
    (call-with-semaphore
     sem
     (λ ()
       (define s (apply string-append (reverse (unbox chunks))))
       (set-box! chunks '())
       (error-text->lines s))))
  (values wrapped read-lines))
