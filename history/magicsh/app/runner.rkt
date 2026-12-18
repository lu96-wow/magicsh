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
         "../editor/commands.rkt"
         (only-in "../../config/main.rkt"
                  user-prompt-config user-builtin-commands user-keymap)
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
    (define registry (sexp-evaluator-registry sexp-eval))
    ;; Apply configured builtin overrides to the same live registry used by
    ;; both shell syntax and the s-exp evaluator.
    (command-registry-overlay! registry user-builtin-commands)
    (parameterize ([current-prompt-config user-prompt-config]
                   [current-shell-commands registry]
                   [current-default-keymap user-keymap])
      (run-repl-session term lease rt sexp-eval))))
