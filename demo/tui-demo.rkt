#lang racket

;;; demo/tui-demo.rkt - scripted input demo for the magicsh TUI
;;;
;;; This runs the real magicsh terminal UI and real session execution.  The
;;; only substitution is the input source: keyboard events come from the
;;; script below instead of tui:read-event.  All demo logic lives under demo/.

(require "../magicsh/app/startup-check.rkt"
         "../magicsh/app/boot.rkt"
         "script-input.rkt")

(define demo-script
  (list
   (wait-ms 600)
   (type-text "echo hello from scripted input")
   (press-key "enter")
   (wait-ms 900)

   (type-text "export DEMO_VALUE=42")
   (press-key "enter")
   (wait-ms 500)
   (type-text "echo value=$DEMO_VALUE")
   (press-key "enter")
   (wait-ms 900)

   ;; Paste event inserts the command; Enter submits it.
   (paste-text "pwd")
   (press-key "enter")
   (wait-ms 800)

   ;; Switch to repl mode, define a shell command, bind it, and call it.
   (press-key "C-t")
   (wait-ms 400)
   (type-text "(define-sh (demo-greet who) (sh-cmd \"echo\" (format \"hi ~a\" who)))")
   (press-key "enter")
   (wait-ms 700)
   (type-text "(bind-shell-command \"demo-greet\" demo-greet)")
   (press-key "enter")
   (wait-ms 600)
   (type-text "(sh-run (sh-cmd \"demo-greet\" \"scripted\"))")
   (press-key "enter")
   (wait-ms 1000)

   ;; Back to shell mode and run the bound command there.
   (press-key "C-t")
   (wait-ms 400)
   (type-text "demo-greet world")
   (press-key "enter")
   (wait-ms 1000)

   (type-text "echo \"scripted demo complete\"")
   (press-key "enter")
   (wait-ms 1200)

   (type-text "exit")
   (press-key "enter")))

(define (main)
  (define checks (run-startup-checks))
  (define fatal? (report-startup-checks! checks (current-error-port)))
  (cond
    [fatal? (exit 1)]
    [else
     (run! #:read-event (make-script-reader demo-script))]))

(main)
