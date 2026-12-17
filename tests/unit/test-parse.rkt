#lang racket

;;; Unit tests for shell lexing, parsing, expansion and incomplete input.

(require rackunit
         racket/list
         "../../magicsh/shell/syntax/ast.rkt"
         "../../magicsh/shell/syntax/lexer.rkt"
         "../../magicsh/shell/syntax/parser.rkt"
         "../../magicsh/shell/syntax/expand.rkt")

(define (word->args wt [status 0]) (expand-word-token wt status))
(define (first-cmd lines [line-idx 0] [item-idx 0])
  (define items (command-line-items (list-ref lines line-idx)))
  (define pl (cdr (list-ref items item-idx)))
  (car (pipeline-commands pl)))

(test-case "words, quotes, escapes"
  (define lines (parse-shell "echo hello 'a b' \"c $X\" d\\ e"))
  (check-equal? (length lines) 1)
  (define cmd (first-cmd lines))
  (check-equal? (length (simple-command-words cmd)) 5)
  (putenv "X" "VAL")
  (check-equal? (append-map word->args (simple-command-words cmd))
                '("echo" "hello" "a b" "c VAL" "d e")))

(test-case "operators and redirections"
  (define ast (parse-shell "a | b && c || d ; e > out 2>> err < in"))
  (check-equal? (length ast) 2)
  (define items (command-line-items (car ast)))
  (check-equal? (map car items) '(start and or))
  (check-equal? (length (pipeline-commands (cdr (car items)))) 2)
  (define cmd2 (first-cmd ast 1))
  (check-equal? (map redir-kind (simple-command-redirs cmd2))
                '(out append in))
  (check-equal? (map redir-fd (simple-command-redirs cmd2)) '(1 2 0))
  ;; pipeline
  (define p1 (pipeline-commands (cdr (car (command-line-items (car ast))))))
  (check-equal? (length (pipeline-commands
                         (cdr (car (command-line-items (car (parse-shell "a | b | c")))))))
                3)
  (check-equal? (length p1) 2))

(test-case "variable expansion / field splitting"
  (putenv "EMPTY" "")
  (putenv "SP" "a  b")
  (define lines (parse-shell "echo $SP \"$SP\" x$EMPTY\"\" $EMPTY \"$EMPTY\""))
  (define cmd (first-cmd lines))
  (define args (append-map word->args (simple-command-words cmd)))
  (check-equal? args '("echo" "a" "b" "a  b" "x" "")))

(test-case "incomplete input"
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "echo \"abc")
                #f))
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "echo hi |")
                #f))
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "echo hi >")
                #f)))

(test-case "comments and sequencing"
  (check-equal? (length (parse-shell "a; b; c")) 3)
  (check-equal? (length (parse-shell "echo hi # comment")) 1))

(test-case "background marker"
  (define cl (first (parse-shell "sleep 1 &")))
  (check-true (command-line-background? cl))
  (define cls (parse-shell "a & b"))
  (check-equal? (length cls) 2)
  (check-true (command-line-background? (car cls)))
  (check-false (command-line-background? (cadr cls)))
  (define andish (first (parse-shell "a && b &")))
  (check-true (command-line-background? andish)))
