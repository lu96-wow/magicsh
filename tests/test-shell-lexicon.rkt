#lang racket

;;; Tests for the shared shell lexical facts and the consumers that must stay
;;; aligned (default command registry, editor scanner, completion/docs cursor
;;; extraction).

(require rackunit
         "../magicsh/env/config.rkt"
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/editor/shell-scan.rkt"
         "../magicsh/completion/context.rkt"
         "../magicsh/docs/target.rkt"
         "../magicsh/syntax/shell-lexicon.rkt")

(test-case "default builtins and scanner lexicon share one source"
  (define specs (hash->list (config-env-command-defs default-config-env)))
  (define builtin-syms
    (for/list ([p (in-list specs)]
               #:when (and (command-spec? (cdr p))
                           (eq? (command-spec-kind (cdr p)) 'builtin)))
      (symbol->string (car p))))
  (define expected (sort (remove-duplicates shell-builtin-names) string<?))
  (check-equal? (sort (remove-duplicates builtin-syms) string<?) expected)
  ;; Scanner roles still order control > definition > builtin.
  (check-equal? (shell-keyword-role "printf") 'syntax-keyword)
  (check-equal? (shell-keyword-role "if") 'syntax-keyword-control)
  (check-equal? (shell-keyword-role "export") 'syntax-keyword-def))

(test-case "completion and docs cursor scanners keep word separator semantics"
  (check-equal? (call-with-values (λ () (completion-prefix-at "FOO=ba" 6 'shell))
                  list)
                '("ba" 4))
  (check-equal? (call-with-values (λ () (completion-prefix-at "(foo" 4 'repl))
                  list)
                '("foo" 1))
  ;; Docs shell target still skips leading assignments and resolves the command.
  (define t (docs-target-at 'shell "FOO=1 echo hi" 12 default-config-env '()))
  (check-equal? (doc-target-name t) "echo"))
