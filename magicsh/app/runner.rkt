#lang racket

;;; magicsh - assemble terminal lease, shell runtime, and s-exp evaluator

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../shell/jobs/table.rkt"
         "../shell/registry.rkt"
         "../shell/sexp/namespace.rkt"
         "loop.rkt")

(provide run-repl)

(define (run-repl term)
  (define lease (make-terminal-lease term))
  (define rt (current-shell-runtime))
  (define sexp-eval (make-sexp-evaluator))
  ;; Shell syntax uses the same command environment collected from the
  ;; configured s-expression dependencies (builtins + custom command lambdas).
  (parameterize ([current-shell-commands (sexp-evaluator-commands sexp-eval)])
    (run-repl-session term lease rt sexp-eval)))
