#lang racket

;;; magicsh/app/signal-support.rkt
;;;
;;; Shared signalfd event draining for TUI host loops.  Converts shell signal
;;; records into the facts the loop needs: an optional fatal shutdown code,
;;; whether SIGCHLD requested job reaping, and any trapped signal actions that
;;; must run in the current session context.

(require "../os/linux/signal.rkt"
         "../os/signals.rkt")

(provide drain-shell-signals!)

;; Returns (values shutdown-code-or-#f chld? trap-action-strings).
(define (drain-shell-signals! #:trap-table [trap-table (hash)])
  (define shutdown #f)
  (define chld? #f)
  ;; Build actions in event order without repeated append.
  (define trap-actions-rev '())
  (for ([ev (in-list (drain-signal-events!))])
    (define signo (signal-event-number ev))
    (define action (signal-event-trap-action trap-table ev))
    (cond
      [(eq? action 'ignore) (void)]
      [(and (pair? action) (eq? (car action) 'command))
       (set! trap-actions-rev (cons (cdr action) trap-actions-rev))]
      [else
       (cond
         [(= signo SIGCHLD) (set! chld? #t)]
         [(or (= signo SIGHUP) (= signo SIGTERM)
              (= signo SIGUSR1) (= signo SIGUSR2))
          (unless shutdown
            (set! shutdown (+ 128 signo)))]
         ;; Default INT/QUIT in the interactive TUI remain UI-level cancels;
         ;; Ctrl-C is a raw key event and never reaches SIGINT.
         [else (void)])]))
  (values shutdown chld? (reverse trap-actions-rev)))
