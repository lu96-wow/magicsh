#lang racket

;;; rebuild/magicsh/app/signal-support.rkt
;;;
;;; Shared signalfd event draining for TUI host loops.  Converts shell signal
;;; records into the two host-level facts the loop needs: an optional fatal
;;; shutdown code (TERM/HUP) and whether SIGCHLD requested job reaping.

(require "../os/linux/signal.rkt")

(provide drain-shell-signals!)

;; Returns (values shutdown-code-or-#f chld?)
(define (drain-shell-signals!)
  (define events (drain-signal-events!))
  (define shutdown #f)
  (define chld? #f)
  (for ([ev (in-list events)])
    (case (signal-event-name ev)
      [(chld) (set! chld? #t)]
      [(term hup)
       (unless shutdown
         (set! shutdown (+ 128 (signal-event-number ev))))]
      [(int quit) (void)]
      [else (void)]))
  (values shutdown chld?))
