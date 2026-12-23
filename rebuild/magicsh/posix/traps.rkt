#lang racket

;;; rebuild/magicsh/posix/traps.rkt
;;;
;;; Pure trap condition normalization/formatting plus functional trap-table
;;; updates over runtime-env shell-state.

(require racket/string
         "state.rkt")

(provide
 trap-signal-table
 trap-normalize-condition
 trap-format-entry
 runtime-env-traps
 runtime-env-with-traps
 runtime-env-set-trap
 runtime-env-remove-trap
 runtime-env-clear-traps)

(define trap-signal-table
  '((1 . "HUP") (2 . "INT") (3 . "QUIT") (4 . "ILL") (5 . "TRAP")
    (6 . "ABRT") (7 . "BUS") (8 . "FPE") (9 . "KILL") (10 . "USR1")
    (11 . "SEGV") (12 . "USR2") (13 . "PIPE") (14 . "ALRM") (15 . "TERM")
    (16 . "STKFLT") (17 . "CHLD") (18 . "CONT") (19 . "STOP") (20 . "TSTP")
    (21 . "TTIN") (22 . "TTOU") (23 . "URG") (24 . "XCPU") (25 . "XFSZ")
    (26 . "VTALRM") (27 . "PROF") (28 . "WINCH") (29 . "IO") (30 . "PWR")
    (31 . "SYS")))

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

(define (trap-format-entry entry)
  (format "trap -- '~a' ~a\n" (cdr entry) (car entry)))
