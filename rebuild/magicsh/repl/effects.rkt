#lang racket

;;; magicsh - REPL effect and synthetic event descriptions
;;;
;;; Responsibility: plain data exchanged between the pure REPL state machine
;;; and the imperative runner.  No IO structures or procedures live here.

(provide
 (struct-out write-ops-effect)
 (struct-out flush-effect)
 (struct-out query-cursor-effect)
 (struct-out run-command-effect)
 (struct-out run-sexp-effect)
 (struct-out exit-effect)
 (struct-out command-finished-event)
 (struct-out cursor-result-event)
 (struct-out job-notice-event))

(struct write-ops-effect (ops) #:transparent)
(struct flush-effect () #:transparent)
(struct query-cursor-effect () #:transparent)
(struct run-command-effect (source) #:transparent)
(struct run-sexp-effect (source) #:transparent)
(struct exit-effect (code) #:transparent)

(struct command-finished-event (exit-code) #:transparent)
(struct cursor-result-event (ok? row col) #:transparent)
(struct job-notice-event (lines) #:transparent)
