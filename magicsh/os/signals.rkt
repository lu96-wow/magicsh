#lang racket

;;; magicsh/os/signals.rkt - shell-level signal exceptions and signal-name parsing
;;;
;;; Responsibility: translate OS signal events into shell control exceptions
;;; and parse user-facing signal names/numbers (kill, sh-kill).  Low-level
;;; signal blocking/signalfd ownership is in os/linux/signal.rkt.

(require racket/string
         "linux/signal.rkt"
         "../posix/traps.rkt")

(provide
 (struct-out shell-interrupted)
 (struct-out shell-signaled)
 signal-number
 signal-name)

(struct shell-interrupted exn:fail (signal) #:transparent)
(struct shell-signaled exn:fail (signal) #:transparent)

;; Returns #f for an unknown signal name/number.
(define (signal-number name)
  (define n
    (cond
      [(exact-integer? name) name]
      [(number? name) (inexact->exact name)]
      [(string? name)
       (define s (string-trim name))
       (and (regexp-match? #px"^[+-]?[0-9]+$" s)
            (string->number s))]
      [else #f]))
  (if n
      (and (>= n 0) n)
      (let* ([s (string-upcase
                 (cond
                   [(symbol? name) (symbol->string name)]
                   [(string? name) (string-trim name)]
                   [else ""]))]
             [core (if (string-prefix? s "SIG") (substring s 3) s)])
        (for/first ([row (in-list trap-signal-table)]
                    #:when (string=? (cdr row) core))
          (car row)))))

;; Signal name for a signal number, or #f when unknown.
(define (signal-name n)
  (and (exact-integer? n)
       (let ([hit (assq n trap-signal-table)])
         (and hit (cdr hit)))))
