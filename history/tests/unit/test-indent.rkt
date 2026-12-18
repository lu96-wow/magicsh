#lang racket

;;; Unit tests for syntax-aware newline indentation (Racket/s-exp and shell).

(require rackunit
         "../../magicsh/editor/indent.rkt")

(test-case "Racket indent: prefix opens a bracket -> leading + 2"
  (check-equal? (racket-indent-for-newline "(foo" 0 4) "  ")
  (check-equal? (racket-indent-for-newline "  (foo bar" 0 10) "    ")
  (check-equal? (racket-indent-for-newline "(a (b" 0 5) "  "))

(test-case "Racket indent: align inside innermost open bracket"
  ;; previous line leaves '(' at col 0 open -> next line indents col+2
  (check-equal? (racket-indent-for-newline "(foo\n" 1 0) "  ")
  (check-equal? (racket-indent-for-newline "(define (foo x\n" 1 0)
                "          ") ; innermost '(' at col 8 -> 10 spaces
  ;; nested bracket stack pops on matching close
  (check-equal? (racket-indent-for-newline "(foo (bar)\n" 1 0) "  ")
  ;; completed top-level form -> dedent to 0
  (check-equal? (racket-indent-for-newline "(foo)\n" 1 0) "")
  ;; no open bracket -> 0
  (check-equal? (racket-indent-for-newline "  plain\n" 1 0) "")
  ;; caret inside a line only counts prefix before caret
  (check-equal? (racket-indent-for-newline "(foo bar)" 0 4) "  "))

(test-case "Racket indent ignores brackets in strings/comments/chars"
  ;; string hides '('; outer '(' at col0 remains -> 2
  (check-equal? (racket-indent-for-newline "(display \"(\"\n" 1 0) "  ")
  ;; comment hides bracket; completed form leaves empty stack -> 0
  (check-equal? (racket-indent-for-newline "(foo) ; (\n" 1 0) "")
  ;; char literal #\( does not open a bracket
  (check-equal? (racket-indent-for-newline "(list #\\()\n" 1 0) "")
  ;; nested block comment hides brackets
  (check-equal? (racket-indent-for-newline "(a #| ( |#)\n" 1 0) ""))

(test-case "shell indent: bracket syntax + leading-whitespace fallback"
  ;; bracket context uses bracket indentation
  (check-equal? (shell-indent-for-newline "{\n" 1 0) "  ")
  (check-equal? (shell-indent-for-newline "  [ -f x\n" 1 0) "    ")
  (check-equal? (shell-indent-for-newline "echo $(\n" 1 0) "        ")
  ;; quotes/comments hide brackets
  (check-equal? (shell-indent-for-newline "echo \"[\"\n" 1 0) "")
  (check-equal? (shell-indent-for-newline "echo hi # (\n" 1 0) "")
  ;; no bracket context: preserve current line leading whitespace verbatim
  (check-equal? (shell-indent-for-newline "  echo \"abc" 0 12) "  ")
  (check-equal? (shell-indent-for-newline "\t  echo ok" 0 10) "\t  "))

(test-case "indent-for-newline mode dispatch"
  (check-equal? (indent-for-newline "(foo" 0 4 'sexp) "  ")
  (check-equal? (indent-for-newline "(foo" 0 4 'racket) "  ")
  (check-equal? (indent-for-newline "  echo x" 0 8 'shell) "  ")
  (check-equal? (indent-for-newline "  x" 0 3 'leading) "  "))
