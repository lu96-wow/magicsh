#lang racket

;;; magicsh - assemble terminal lease, shell runtime, and s-exp evaluator

(require racket/runtime-path
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../shell/command.rkt"
         "../shell/jobs/table.rkt"
         "../shell/registry.rkt"
         "../shell/sexp/deps.rkt"
         "../shell/sexp/namespace.rkt"
         "../ui/prompt.rkt"
         (only-in "../../config/main.rkt"
                  user-prompt-config user-builtin-commands)
         "loop.rkt")

(define-runtime-path builtins-config-path "../../config/builtins.rkt")

(provide run-repl)

(define (run-repl term)
  (define lease (make-terminal-lease term))
  (define rt (current-shell-runtime))
  ;; config/builtins.rkt is an additional s-expression dependency so exported
  ;; configured command values are callable directly in s-exp mode too.
  (parameterize ([current-sexp-env-dependencies
                  (append (current-sexp-env-dependencies)
                          (list (path->string builtins-config-path)))])
    (define sexp-eval (make-sexp-evaluator))
    ;; Shell syntax uses the command environment collected from configured
    ;; s-expression dependencies, then applies configured builtin overrides
    ;; (config/builtins.rkt) last so user configuration wins.
    (parameterize ([current-prompt-config user-prompt-config]
                   [current-shell-commands
                    (commands+ (sexp-evaluator-commands sexp-eval)
                               user-builtin-commands)])
      (run-repl-session term lease rt sexp-eval))))
