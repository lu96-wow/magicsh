#lang racket

;;; magicsh - interactive main-screen buoy demo (simulated command execution)
;;;
;;; Demonstrates the terminal lifecycle (explicit terminal-open!/close!), pure
;;; buoy plans serialized through render/sink, cooked handoff via lease-run!, and
;;; DSR prompt reclaim without running a real shell.  Mouse tracking and the
;;; alternate screen stay off.
;;;
;;; Try: typing, arrows, Ctrl+A/E/K/U/C, Ctrl/Alt word navigation,
;;; "partial" + Enter (foreground output without newline), any command +
;;; Enter (simulated foreground handoff), "exit"/"quit" + Enter.

(require racket/port
         (only-in tui read-event flush! resize-event?
                  resize-event-rows resize-event-cols)
         "../magicsh/tty/terminal.rkt"
         "../magicsh/tty/lease.rkt"
         "../magicsh/render/sink.rkt"
         "../magicsh/ui/buoy/state.rkt"
         "../magicsh/ui/buoy/plans.rkt"
         "../magicsh/ui/buoy/event.rkt"
         "../magicsh/editor/model.rkt"
         "../magicsh/editor/command.rkt"
         "../magicsh/editor/state.rkt"
         "../magicsh/editor/edit.rkt"
         "../magicsh/editor/commands.rkt"
         "../magicsh/editor/dispatch.rkt")

(define (render! b)
  (define-values (ops b*) (buoy-render-plan b))
  (write-ops! ops (current-output-port))
  (flush-output (current-output-port))
  b*)

(define (reclaim-and-draw! lease b)
  (define-values (ok r c) (lease-query-cursor! lease))
  (define-values (ops b1)
    (buoy-reclaim-plan b (if ok r (buoy-row b)) (if ok c 0)))
  (define b2 (buoy-reset-input b1))
  (define-values (ops2 b3) (buoy-render-plan b2))
  (write-ops! (append ops ops2) (current-output-port))
  (flush-output (current-output-port))
  b3)

(define (run-repl term)
  (define lease (make-terminal-lease term))
  (define-values (ok r c) (lease-query-cursor! lease))
  (define b0 (make-buoy (terminal-rows term) (terminal-cols term)
                        (if ok r 0) (if ok c 0) "magicsh$ "))
  (define b (render! b0))
  (let loop ([b b])
    (define ev (read-event))
    (define-values (b1 tr) (buoy-dispatch-event b ev))
    (define outcome (transition-outcome tr))
    (cond
      [(resize-event? ev)
       (terminal-update-size! term)
       (loop (render! b1))]
      [(eq? outcome 'submit)
       (define-values (ops1 b2) (buoy-render-plan b1))
       (define-values (ops2 b3) (buoy-commit-plan b2))
       (write-ops! (append ops1 ops2) (current-output-port))
       (flush-output (current-output-port))
       (define cmd (editor-text (buoy-editor b3)))
       (cond
         [(or (string=? cmd "exit") (string=? cmd "quit"))
          (void)]
         [else
          (unless (string=? cmd "")
            (lease-run! lease
              (λ ()
                (define msg
                  (if (string=? cmd "partial")
                      "partial output (no newline)"
                      (string-append "[racket demo] would run: " cmd "\n")))
                (write-bytes (string->bytes/utf-8 msg) (current-output-port))
                (flush-output (current-output-port)))))
          (loop (reclaim-and-draw! lease b3))])]
      [(eq? outcome 'cancel)
       (loop (render! (buoy-reset-input b1)))]
      [else
       (loop (render! b1))])))

(define term (terminal-open!))
(with-handlers
    ([exn?
      (λ (e)
        (terminal-close! term)
        (raise e))])
  (run-repl term)
  (terminal-close! term))
(display "bye.\n")
(flush-output)
