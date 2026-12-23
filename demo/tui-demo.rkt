#lang racket

;;; demo/tui-demo.rkt - scripted showcase of magicsh's interactive features
;;;
;;; Runs the real magicsh TUI and real session execution.  Only the keyboard
;;; input source is replaced by a program; every demo action goes through the
;;; same ui-handle-key/paste path as a human typing.  All demo logic lives in
;;; demo/, never in magicsh/.
;;;
;;; The step list itself lives in showcase-script.rkt (env, define-sh,
;;; define-sh-lambda, sh-parse, completion/docs, snapshot switching); this
;;; entry only wires that script into the real TUI.

(require "../magicsh/app/startup-check.rkt"
         "../magicsh/app/boot.rkt"
         "script-input.rkt"
         "showcase-script.rkt")

(define (main)
  (define checks (run-startup-checks))
  (define fatal? (report-startup-checks! checks (current-error-port)))
  (cond
    [fatal? (exit 1)]
    [else
     (run! #:read-event (make-script-reader showcase-script))]))

(module+ main
  (main))
