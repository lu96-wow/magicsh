#lang racket

;;; Unit tests for shell input coloring: bracket depth/pair matching, strings,
;;; comments, variables, operators, keywords, and layered face composition.

(require rackunit
         racket/list
         racket/string
         "../../magicsh/editor/shell-scan.rkt"
         "../../magicsh/editor/sexp-scan.rkt"
         "../../magicsh/ui/shell-theme.rkt"
         "../../magicsh/ui/syntax-theme.rkt"
         "../../magicsh/ui/styled.rkt")

(define (shell-role str line col)
  (shell-role-at (scan-shell-text str) line col))
(define (shell-syntax str line col)
  (shell-syntax-role-at (scan-shell-text str) line col))

(test-case "shell bracket depth and strict pairing"
  (define src "if [ -f \"$x\" ]; then (echo {a}) fi")
  (define s (scan-shell-text src))
  (check-equal? (shell-role-at s 0 3) 'bracket-depth-0-bracket)
  (check-equal? (shell-role-at s 0 4) 'bracket-depth-0)
  (check-equal? (shell-pair-at s 0 3) '(0 . 13))
  (check-equal? (shell-pair-at s 0 13) '(0 . 3))
  ;; nested inside () / {}
  (check-equal? (shell-role-at s 0 21) 'bracket-depth-0-bracket)
  (check-equal? (shell-role-at s 0 27) 'bracket-depth-1-bracket)
  (check-equal? (shell-role-at s 0 29) 'bracket-depth-1-bracket)
  (check-equal? (shell-role-at s 0 30) 'bracket-depth-0-bracket)
  (check-equal? (shell-pair-at s 0 27) '(0 . 29))
  ;; brackets inside strings do not participate
  (define qs "echo \"(\" (x)")
  (check-false (shell-pair-at (scan-shell-text qs) 0 6))
  (check-equal? (shell-pair-at (scan-shell-text qs) 0 9) '(0 . 11)))

(test-case "multiline shell quotes and bracket stack carry across lines"
  (define src "(echo \"a\n(b)\" [x])")
  (define s (scan-shell-text src))
  (check-true (shell-scan-complete? s))
  (check-equal? (shell-role-at s 1 1) 'bracket-depth-0)
  (check-equal? (shell-pair-at s 0 0) '(1 . 8))
  (check-equal? (shell-syntax-role-at s 1 1) 'syntax-string)
  (check-equal? (shell-syntax-role-at s 1 3) 'syntax-string))

(test-case "shell comments only start at token boundaries"
  (define src "echo a#b # real comment")
  (define s (scan-shell-text src))
  (check-equal? (shell-syntax-role-at s 0 6) #f)
  (check-equal? (shell-syntax-role-at s 0 7) #f)
  (check-equal? (shell-syntax-role-at s 0 9) 'syntax-comment)
  (check-equal? (shell-syntax-role-at s 0 20) 'syntax-comment))

(test-case "shell strings, variables, operators, numbers and keywords"
  (define src "if [ -f \"$x\" ]; then echo 42")
  (check-equal? (shell-syntax src 0 0) 'syntax-keyword-control)
  (check-equal? (shell-syntax src 0 8) 'syntax-string)
  (check-equal? (shell-syntax src 0 9) 'syntax-variable)
  (check-equal? (shell-syntax src 0 14) 'syntax-operator)
  (check-equal? (shell-syntax src 0 16) 'syntax-keyword-control)
  (check-equal? (shell-syntax src 0 21) 'syntax-keyword)
  (check-equal? (shell-syntax src 0 26) 'syntax-number)
  ;; single quote is a string and hides variables/brackets
  (define sq "echo '$x ('")
  (check-equal? (shell-syntax sq 0 6) 'syntax-string)
  (check-equal? (shell-syntax sq 0 7) 'syntax-string)
  (check-false (shell-pair-at (scan-shell-text sq) 0 10)))

(test-case "shell face composition: bracket bg + syntax fg + cursor pair"
  (define src "if [ -f \"$x\" ]; then echo hi # c")
  (define s (scan-shell-text src))
  (define faces (shell-scan->face-lines s (cons 0 3)))
  (define line0 (vector-ref faces 0))
  ;; cursor on '[' at col3: both pair brackets become match (bold, fg lightened)
  (define fb (vector-ref line0 3))
  (check-true (face? fb))
  (check-true (and (memq 'bold (face-attrs fb)) #t))
  (check-true (rgb? (face-bg fb)))
  (define fe (vector-ref line0 13))
  (check-true (and (memq 'bold (face-attrs fe)) #t))
  ;; keyword outside brackets has foreground but no bracket background
  (define fk (vector-ref line0 0))
  (check-true (face? fk))
  (check-true (rgb? (face-fg fk)))
  (check-false (face-bg fk))
  ;; variable inside brackets keeps bracket depth bg + variable fg
  (define fv (vector-ref line0 11))
  (check-true (face? fv))
  (check-true (rgb? (face-fg fv)))
  (check-true (rgb? (face-bg fv)))
  ;; other shell words use the word-color layer (same-word palette)
  (define plain (scan-shell-text "hi there"))
  (define plain-faces (vector-ref (shell-scan->face-lines plain (cons 0 0)) 0))
  (check-false (face? (vector-ref plain-faces 0))) ; caret word "hi" suppressed
  (check-true (face? (vector-ref plain-faces 3))) ; "there" is word-colored
  (check-true (rgb? (face-fg (vector-ref plain-faces 3)))))

(test-case "shell bare words: same word same color, numbers excluded"
  (define s (scan-shell-text "foo bar foo 42"))
  (define r0 (shell-word-role-at s 0 0))
  (define r8 (shell-word-role-at s 0 8))
  (check-true (and r0 (symbol? r0)))
  (check-equal? r8 r0)
  ;; number gets syntax-number, not word-color
  (check-false (shell-word-role-at s 0 12))
  (check-equal? (shell-syntax-role-at s 0 12) 'syntax-number)
  ;; keyword/builtin words get keyword syntax role plus underlying word role
  (define s2 (scan-shell-text "pwd echo hi"))
  (check-equal? (shell-syntax-role-at s2 0 0) 'syntax-keyword)
  (check-true (symbol? (shell-word-role-at s2 0 0)))
  (check-equal? (shell-syntax-role-at s2 0 4) 'syntax-keyword)
  (check-true (symbol? (shell-word-role-at s2 0 9))))

(test-case "shell scanner tolerates incomplete quotes"
  (define s (scan-shell-text "echo \"abc"))
  (check-false (shell-scan-complete? s))
  (check-equal? (shell-syntax-role-at s 0 7) 'syntax-string))
