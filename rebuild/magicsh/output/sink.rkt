#lang racket

;;; rebuild/magicsh/output/sink.rkt - final serialization sink for semantic terminal ops
;;;
;;; Responsibility: the ONLY place that turns UI op sequences into terminal
;;; bytes.  magicsh owns the main screen in raw mode, so newline is CRLF by
;;; default.  The outer runner decides when to flush after writing.

(require racket/port
         racket/string
         "../ui/render/op.rkt"
         "../ui/render/styled.rkt")

(provide
 ops->bytes
 write-ops!
 current-op-newline)

(define current-op-newline (make-parameter #"\r\n"))

(define (csi params final)
  (bytes-append #"\e[" (string->bytes/utf-8 params) final))

(define (color-sgr color fg?)
  (define base (if fg? 30 40))
  (define bright-base (if fg? 90 100))
  (define extended (if fg? 38 48))
  (cond
    [(symbol? color)
     (define s (symbol->string color))
     (define bright? (and (> (string-length s) 7)
                          (string=? (substring s 0 7) "bright-")))
     (define core (if bright? (substring s 7) s))
     (define idx
       (let loop ([names '(black red green yellow blue magenta cyan white)]
                  [i 0])
         (cond
           [(null? names) #f]
           [(string=? (symbol->string (car names)) core) i]
           [else (loop (cdr names) (add1 i))])))
     (and idx (list (+ (if bright? bright-base base) idx)))]
    [(exact-nonnegative-integer? color)
     (list extended 5 color)]
    [(rgb? color)
     (list extended 2 (rgb-r color) (rgb-g color) (rgb-b color))]
    [else #f]))

(define (face->sgr-params f)
  (cond
    [(not f) '()]
    [else
     (define attrs (face-attrs f))
     (append
      (for/list ([a (in-list attrs)]
                 #:when (memq a '(bold dim italic underline reverse)))
        (case a
          [(bold) 1]
          [(dim) 2]
          [(italic) 3]
          [(underline) 4]
          [(reverse) 7]))
      (or (color-sgr (face-fg f) #t) '())
      (or (color-sgr (face-bg f) #f) '()))]))

(define (sgr params)
  (if (null? params)
      #""
      (csi (string-join (map number->string params) ";") #"m")))

(define face-sgr-cache (make-weak-hash))

(define (face->sgr-bytes face)
  (if (not face)
      #""
      (hash-ref face-sgr-cache face
                (λ ()
                  (define b (sgr (face->sgr-params face)))
                  (hash-set! face-sgr-cache face b)
                  b))))

(define (op->bytes o)
  (define args (op-args o))
  (case (op-kind o)
    [(text) (string->bytes/utf-8 (car args))]
    [(styled-text)
     (define text (car args))
     (define face (cadr args))
     (if (not face)
         (string->bytes/utf-8 text)
         (bytes-append (face->sgr-bytes face)
                       (string->bytes/utf-8 text)
                       #"\e[0m"))]
    [(newline) (current-op-newline)]
    [(move)
     (csi (format "~a;~a" (add1 (car args)) (add1 (cadr args))) #"H")]
    [(clear-eol) (csi "" #"K")]
    [(clear-line) (csi "2" #"K")]
    [(scroll-region)
     (csi (format "~a;~a" (add1 (car args)) (add1 (cadr args))) #"r")]
    [(scroll-region-reset) (csi "" #"r")]
    [(scroll-up) (csi (number->string (car args)) #"S")]
    [(scroll-down) (csi (number->string (car args)) #"T")]
    [(cursor-show) (csi "?25" #"h")]
    [(cursor-hide) (csi "?25" #"l")]
    [(style-reset) (csi "0" #"m")]
    [(save) #"\e7"]
    [(restore) #"\e8"]
    [else (error 'op->bytes "unknown op kind: ~a" (op-kind o))]))

(define (ops->bytes ops)
  (unless (op-seq? ops)
    (error 'ops->bytes "expected op sequence"))
  (apply bytes-append (for/list ([o (in-list ops)]) (op->bytes o))))

(define (write-ops! ops [port (current-output-port)])
  (write-bytes (ops->bytes ops) port)
  (void))
