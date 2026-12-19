#lang racket

;;; rebuild/magicsh/exec/signals.rkt - shell-level signal exceptions and signal-name parsing
;;;
;;; Responsibility: translate OS signal events into shell control exceptions
;;; and parse user-facing signal names/numbers (kill, sh-kill).  Low-level
;;; signal blocking/signalfd ownership is in os/linux/signal.rkt.

(require racket/string
         "../os/linux/signal.rkt")

(provide
 (struct-out shell-interrupted)
 (struct-out shell-signaled)
 signal-number)

(struct shell-interrupted exn:fail (signal) #:transparent)
(struct shell-signaled exn:fail (signal) #:transparent)

;; Returns #f for an unknown signal name.
(define (signal-number name)
  (define n
    (cond
      [(exact-integer? name) name]
      [(number? name) (inexact->exact name)]
      [(string? name) (string->number name)]
      [else #f]))
  (if n
      n
      (let* ([s (string-upcase
                 (cond
                   [(symbol? name) (symbol->string name)]
                   [(string? name) name]
                   [else ""]))]
             [core (if (string-prefix? s "SIG") (substring s 3) s)])
        (cond
          [(string=? core "HUP") SIGHUP]
          [(string=? core "INT") SIGINT]
          [(string=? core "QUIT") SIGQUIT]
          [(string=? core "KILL") SIGKILL]
          [(string=? core "TERM") SIGTERM]
          [(string=? core "CONT") SIGCONT]
          [(string=? core "STOP") SIGSTOP]
          [(string=? core "TSTP") SIGTSTP]
          [else #f]))))
