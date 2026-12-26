#lang racket

;;; magicsh/posix/traps.rkt
;;;
;;; Pure trap condition normalization/formatting plus functional trap-table
;;; updates over runtime-env shell-state.
;;;
;;; Supported non-EXIT trap conditions are deliberately limited to signals
;;; that do not collide with Racket runtime handlers (fatal faults, SIGPIPE,
;;; SIGWINCH owned by racket-tui, timer signals) or shell job-control
;;; internals (SIGCHLD reaping, SIGTSTP/TTIN/TTOU ignores).

(require racket/string)

(provide
 trap-signal-table
 trap-trappable-number?
 trap-supported-condition?
 trap-normalize-condition
 trap-table-action
 trap-ignored-signal-numbers
 trap-table-has-signal-actions?
 trap-format-entry)

(define trap-signal-table
  '((1 . "HUP") (2 . "INT") (3 . "QUIT") (4 . "ILL") (5 . "TRAP")
    (6 . "ABRT") (7 . "BUS") (8 . "FPE") (9 . "KILL") (10 . "USR1")
    (11 . "SEGV") (12 . "USR2") (13 . "PIPE") (14 . "ALRM") (15 . "TERM")
    (16 . "STKFLT") (17 . "CHLD") (18 . "CONT") (19 . "STOP") (20 . "TSTP")
    (21 . "TTIN") (22 . "TTOU") (23 . "URG") (24 . "XCPU") (25 . "XFSZ")
    (26 . "VTALRM") (27 . "PROF") (28 . "WINCH") (29 . "IO") (30 . "PWR")
    (31 . "SYS")))

;; Signals whose trap table entries are dispatched by the shell signalfd
;; loop.  HUP/INT/QUIT/TERM are already part of the shell job-control mask;
;; USR1/USR2 are safe because Racket does not install handlers for them.
(define trap-trappable-numbers '(1 2 3 10 12 15))

(define (trap-condition-for-number n)
  (define hit (assq n trap-signal-table))
  (and hit (cdr hit)))

(define (trap-trappable-number? n)
  (and (memv n trap-trappable-numbers) #t))

(define (trap-trappable-condition? condition)
  (for/or ([n (in-list trap-trappable-numbers)])
    (equal? (trap-condition-for-number n) condition)))

(define (trap-supported-condition? condition)
  (or (string=? condition "EXIT")
      (trap-trappable-condition? condition)))

(define (trap-normalize-condition s)
  (define u (string-upcase s))
  (cond
    [(or (string=? u "0") (string=? u "EXIT")) "EXIT"]
    [else
     (define stripped
       (if (string-prefix? u "SIG") (substring u 3) u))
     (define numeric
       (and (regexp-match? #px"^[0-9]+$" u)
            (string->number u)))
     (cond
       [numeric
        (define hit (assq numeric trap-signal-table))
        (and hit (cdr hit))]
       [else
        (for/first ([row (in-list trap-signal-table)]
                    #:when (string=? (cdr row) stripped))
          (cdr row))])]))

;; Classify the trap table entry for one signal number:
;;   'default           -> no trap entry (default shell/OS behavior)
;;   'ignore            -> trap '' SIG (ignore)
;;   '(command . action)-> code to execute in the current shell context
(define (trap-table-action table n)
  (define condition (trap-condition-for-number n))
  (cond
    [(and condition (hash-has-key? table condition))
     (define action (hash-ref table condition))
     (if (string=? action "")
         'ignore
         (cons 'command action))]
    [else 'default]))

(define (trap-ignored-signal-numbers table)
  (for/list ([n (in-list trap-trappable-numbers)]
             #:when (eq? 'ignore (trap-table-action table n)))
    n))

(define (trap-table-has-signal-actions? table)
  (for/or ([n (in-list trap-trappable-numbers)])
    (not (eq? 'default (trap-table-action table n)))))

(define (trap-format-entry entry)
  (format "trap -- '~a' ~a\n" (cdr entry) (car entry)))
