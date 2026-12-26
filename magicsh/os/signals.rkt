#lang racket

;;; magicsh/os/signals.rkt - shell-level signal exceptions and signal-name parsing
;;;
;;; Responsibility: translate OS signal events into shell control exceptions,
;;; parse user-facing signal names/numbers (kill, sh-kill), and hold the
;;; dynamic execution-context registers used by the signalfd dispatcher
;;; (active trap table + per-computation pending event inbox).  Low-level
;;; signal blocking/signalfd ownership is in os/linux/signal.rkt.

(require racket/string
         "linux/signal.rkt"
         "../posix/traps.rkt"
         "../exec/control.rkt")

(provide
 (struct-out shell-interrupted)
 (struct-out shell-signaled)
 (struct-out shell-subshell-signaled)
 raise-shell-default-signal!
 signal-number
 signal-name
 signal-event-trap-action
 current-trap-table
 current-signal-inbox
 queue-signal-event!
 signal-inbox-nonempty?
 drain-signal-inbox!)

(struct shell-interrupted exn:fail (signal) #:transparent)
(struct shell-signaled exn:fail (signal) #:transparent)
;; Default-action signal received while executing a simulated subshell frame:
;; abort only the subshell frame with status 128+signal, not the outer shell.
(struct shell-subshell-signaled exn:fail (signal) #:transparent)

;; Raise the shell-level default consequence of SIGNO.  Inside a simulated
;; subshell frame this is a subshell-local termination; at top level INT/QUIT
;; map to shell-interrupted and other termination signals to shell-signaled.
(define (raise-shell-default-signal! signo)
  (cond
    [(> (current-subshell-depth) 0)
     (raise (shell-subshell-signaled "subshell terminated by signal"
                                     (current-continuation-marks)
                                     signo))]
    [(or (= signo SIGINT) (= signo SIGQUIT))
     (raise (shell-interrupted "shell interrupted by signal"
                               (current-continuation-marks)
                               signo))]
    [else
     (raise (shell-signaled "shell terminated by signal"
                            (current-continuation-marks)
                            signo))]))

;; Classify one OS signal event against the active trap table.
;;   'default | 'ignore | (cons 'command ACTION)
;; Signals outside the dispatcher whitelist are always classified as default.
(define (signal-event-trap-action table ev)
  (define signo (signal-event-number ev))
  (if (trap-trappable-number? signo)
      (trap-table-action table signo)
      'default))

;; Active trap table for the currently executing shell ctx.  run-comp
;; parameterizes this from the ctx runtime-env on every computation boundary so
;; foreground waits and job waits see the correct (possibly subshell-reset)
;; table.
(define current-trap-table (make-parameter (hash)))

;; Optional mutable inbox for signal events that must be executed as trap
;; actions after the current waiting primitive returns.  The box stores events
;; in reverse chronological order; drain-signal-inbox! returns chronological.
(define current-signal-inbox (make-parameter #f))

;; Queue an event for the enclosing computation boundary.  When no inbox is
;; installed (e.g. a direct wait outside run-comp) the event is intentionally
;; dropped rather than storing process-global mutable queued state.
(define (queue-signal-event! ev)
  (define b (current-signal-inbox))
  (when (box? b)
    (set-box! b (cons ev (unbox b))))
  (void))

(define (signal-inbox-nonempty?)
  (define b (current-signal-inbox))
  (and (box? b) (pair? (unbox b))))

(define (drain-signal-inbox!)
  (define b (current-signal-inbox))
  (cond
    [(not (box? b)) '()]
    [else
     (define events (reverse (unbox b)))
     (set-box! b '())
     events]))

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
