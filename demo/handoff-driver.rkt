#lang racket

;;; magicsh - real-pty foreground handoff driver
;;;
;;; Run under tests/pty/pty-handoff.py. Verifies main-screen buoy rendering,
;;; raw/cooked termios handoff, DSR cursor reclaim, exception safety, and that
;;; the alternate screen / mouse tracking stay disabled.

(require racket/port
         (only-in tui
                  read-event key-event no-mods mods
                  flush!)
         "../magicsh/os/linux/termios.rkt"
         "../magicsh/tty/terminal.rkt"
         "../magicsh/tty/lease.rkt"
         "../magicsh/ui/op.rkt"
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

(define (assert! name ok)
  (unless ok
    (eprintf "DRIVER FAIL: ~a\n" name)
    (flush-output)
    (exit 2)))

(define (raw-mode?)
  (define st (read-termios-state))
  (and (not (termios-canonical? st))
       (not (termios-echo? st))
       (not (termios-opost? st))))

(define (cooked-mode?)
  (define st (read-termios-state))
  (and (termios-canonical? st)
       (termios-echo? st)
       (termios-opost? st)))

(define (emit! ops)
  (write-ops! ops (current-output-port))
  (flush-output (current-output-port)))

(define (render! b)
  (define-values (ops b*) (buoy-render-plan b))
  (emit! ops)
  b*)

(define (send-text! b s)
  (for/fold ([b b]) ([ch (in-string s)])
    (define-values (b* tr)
      (buoy-dispatch-event b (key-event ch no-mods)))
    b*))

(define (submit-synthetic! b text)
  (define b1 (send-text! b text))
  (define-values (b2 tr)
    (buoy-dispatch-event b1 (key-event 'enter no-mods)))
  (assert! "synthetic enter submits" (eq? (transition-outcome tr) 'submit))
  (define-values (ops1 b3) (buoy-render-plan b2))
  (define-values (ops2 b4) (buoy-commit-plan b3))
  (emit! (append ops1 ops2))
  b4)

(define (reclaim! lease b)
  (define-values (ok r c) (lease-query-cursor! lease))
  (assert! "DSR cursor query ok" ok)
  (define-values (ops1 b1)
    (buoy-reclaim-plan b (if ok r (buoy-row b)) (if ok c 0)))
  (define b2 (buoy-reset-input b1))
  (define-values (ops2 b3) (buoy-render-plan b2))
  (emit! (append ops1 ops2))
  b3)

(define (read-user-input! b)
  ;; stdout OSC title marker: Python harness sends "echo hi\r" when seen
  (write-bytes (string->bytes/utf-8 "\e]2;MAGICSH_INPUT_READY\e\\")
               (current-output-port))
  (flush-output (current-output-port))
  (let loop ([b b] [outcome 'handled])
    (if (eq? outcome 'submit)
        b
        (let ()
          (define ev (read-event))
          (define-values (b1 tr) (buoy-dispatch-event b ev))
          (define o (transition-outcome tr))
          (define b2 (render! b1))
          (loop b2 (if (symbol? o) o outcome))))))

(define (run! term)
  (define lease (make-terminal-lease term))
  (assert! "raw mode at session start" (raw-mode?))
  (emit! (list (op-text "MAGICSH PTY HANDOFF")
               (op-newline)
               (op-text "HISTORY-LINE-1")
               (op-newline)))
  (define-values (ok r0 c0) (lease-query-cursor! lease))
  (assert! "initial DSR query ok" ok)
  (assert! "initial cursor after history" (and (= r0 2) (= c0 0)))
  (define b0 (make-buoy (terminal-rows term) (terminal-cols term)
                        r0 c0 "test$ "))
  (define b (render! b0))
  (define b1 (read-user-input! b))
  (assert! "received real pty input"
           (string=? (editor-text (buoy-editor b1)) "echo hi"))
  (define-values (ops1 b2) (buoy-render-plan b1))
  (define-values (ops2 b3) (buoy-commit-plan b2))
  (emit! (append ops1 ops2))
  (define bcur b3)

  ;; Phase A: foreground output ending with newline (cooked OPOST)
  (lease-run! lease
    (λ ()
      (assert! "cooked mode during A" (cooked-mode?))
      (write-bytes (string->bytes/utf-8 "PROG-A\nPROG-A2\n")
                   (current-output-port))
      (flush-output)))
  (assert! "raw mode after A" (raw-mode?))
  (set! bcur (reclaim! lease bcur))

  ;; Phase B: output without trailing newline
  (set! bcur (submit-synthetic! bcur "prog-b"))
  (lease-run! lease
    (λ ()
      (assert! "cooked mode during B" (cooked-mode?))
      (write-bytes (string->bytes/utf-8 "PARTIAL") (current-output-port))
      (flush-output)))
  (assert! "raw mode after B" (raw-mode?))
  (set! bcur (reclaim! lease bcur))

  ;; Phase C: program moves cursor via ANSI
  (set! bcur (submit-synthetic! bcur "prog-c"))
  (lease-run! lease
    (λ ()
      (assert! "cooked mode during C" (cooked-mode?))
      (write-bytes (string->bytes/utf-8 (string-append "\e[12;1H" "PROG-C"))
                   (current-output-port))
      (flush-output)))
  (assert! "raw mode after C" (raw-mode?))
  (set! bcur (reclaim! lease bcur))

  ;; Phase D: exception during handoff reacquires raw mode
  (set! bcur (submit-synthetic! bcur "throw-cmd"))
  (with-handlers
      ([(λ (_) #t) (λ (e) (assert! "caught foreground exception" (eq? e 'boom)))])
    (lease-run! lease
      (λ ()
        (assert! "cooked mode during D" (cooked-mode?))
        (write-bytes (string->bytes/utf-8 "THROW-PART") (current-output-port))
        (flush-output)
        (raise 'boom))))
  (assert! "raw mode after D exception" (raw-mode?))
  (assert! "lease reacquired after D" (not (lease-released? lease)))
  (set! bcur (reclaim! lease bcur))

  ;; Phase E: bottom-row mid-line cursor -> reclaim scrolls
  (set! bcur (submit-synthetic! bcur "bottom-cmd"))
  (lease-run! lease
    (λ ()
      (assert! "cooked mode during E" (cooked-mode?))
      (write-bytes (string->bytes/utf-8 (string-append "\e[20;5H" "BOTTOM-PART"))
                   (current-output-port))
      (flush-output)))
  (assert! "raw mode after E" (raw-mode?))
  (set! bcur (reclaim! lease bcur))
  bcur)

(define term (terminal-open!))
(with-handlers
    ([exn?
      (λ (e)
        (terminal-close! term)
        (raise e))])
  (run! term)
  (terminal-close! term))
(assert! "cooked mode restored after session exit" (cooked-mode?))
(display "\nPTY-OK\n")
(flush-output)
(exit 0)
