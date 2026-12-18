#lang racket

;;; Unit tests for shell lexing, parsing, expansion and incomplete input.

(require rackunit
         racket/list
         "../../magicsh/shell/syntax/ast.rkt"
         "../../magicsh/shell/syntax/lexer.rkt"
         "../../magicsh/shell/syntax/parser.rkt"
         "../../magicsh/shell/syntax/expand.rkt")

(define (word-token->display wt)
  (string-join
   (for/list ([p (in-list (word-token-pieces wt))])
     (cond
       [(lit? p) (lit-text p)]
       [(var? p) (string-append "$" (var-name p))]
       [(cmdsub? p) (string-append "$[" (cmdsub-source p) "]")]
       [else ""]))
   ""))

(define (word->args wt [status 0]) (expand-word-token wt status))
(define (first-cmd lines [line-idx 0] [item-idx 0])
  (define items (command-line-items (list-ref lines line-idx)))
  (define pl (cdr (list-ref items item-idx)))
  (car (pipeline-commands pl)))

(test-case "groups, subshells, and incomplete compound input"
  ;; group with redirection
  (define lines (parse-shell "{ a; b; } > out"))
  (define cmd (first-cmd lines))
  (check-true (compound-command? cmd))
  (check-equal? (compound-command-kind cmd) 'group)
  (check-equal? (length (compound-command-lines cmd)) 2)
  (check-equal? (map redir-kind (compound-command-redirs cmd)) '(out))
  ;; subshell as pipeline stage + negation
  (define lines2 (parse-shell "! [ echo hi | cat ]"))
  (define pl (cdr (car (command-line-items (car lines2)))))
  (define scmd (car (pipeline-commands pl)))
  (check-true (compound-command? scmd))
  (check-equal? (compound-command-kind scmd) 'subshell)
  (check-true (compound-command-negated? scmd))
  ;; braces/brackets inside argument words stay literal
  (define cmd3 (first-cmd (parse-shell "echo {x} [ab]*")))
  (check-equal? (map word-token->display (simple-command-words cmd3))
                '("echo" "{x}" "[ab]*"))
  ;; incomplete compounds
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "{ echo hi")
                #f))
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "[ echo hi")
                #f))
  ;; nested compounds parse
  (define nested (first-cmd (parse-shell "{ [ echo hi ] ; }")))
  (check-true (compound-command? nested))
  (check-equal? (length (compound-command-lines nested)) 1))

(test-case "lexer/parser state transitions"
  ;; separators (; / newline / comment) reset command position so a following
  ;; '{' or '[' is recognized as a compound delimiter
  (define after-semi (first-cmd (parse-shell "a; { echo hi; }") 1))
  (check-true (compound-command? after-semi))
  (check-equal? (compound-command-kind after-semi) 'group)
  (define after-comment (first-cmd (parse-shell "# lead\n{ echo hi; }")))
  (check-true (compound-command? after-comment))
  ;; && starts a new command position for a subshell
  (define items (command-line-items (car (parse-shell "a && [ echo hi ]"))))
  (define second (car (pipeline-commands (cdr (list-ref items 1)))))
  (check-true (compound-command? second))
  (check-equal? (compound-command-kind second) 'subshell)
  ;; '!' keeps command position and composes with groups
  (define neg-group (first-cmd (parse-shell "! { echo hi; }")))
  (check-true (compound-command? neg-group))
  (check-true (compound-command-negated? neg-group))
  ;; delimiters inside quoted words do not affect lexer nesting state
  (define quoted-brace
    (first-cmd (parse-shell "{ echo '}'; }")))
  (define inner (first-cmd (compound-command-lines quoted-brace)))
  (check-equal? (map word-token->display (simple-command-words inner))
                '("echo" "}")))

(test-case "negation prefixes and extended redirections"
  (define cmd (first-cmd (parse-shell "! false")))
  (check-true (simple-command-negated? cmd))
  (define cmd2 (first-cmd (parse-shell "!!! false")))
  (check-true (simple-command-negated? cmd2))
  (define cmd3 (first-cmd (parse-shell "!! false")))
  (check-false (simple-command-negated? cmd3))
  (define cmd4 (first-cmd (parse-shell "! A=1 cmd arg")))
  (check-true (simple-command-negated? cmd4))
  (check-equal? (map car (simple-command-assignments cmd4)) '("A"))
  (check-equal? (map word-token->display (simple-command-words cmd4))
                '("cmd" "arg"))
  ;; '!' inside a word is not a negation prefix
  (define cmd5 (first-cmd (parse-shell "echo hi! there")))
  (check-false (simple-command-negated? cmd5))
  (check-equal? (map word-token->display (simple-command-words cmd5))
                '("echo" "hi!" "there"))
  ;; |& connector metadata
  (define pl (cdr (car (command-line-items (car (parse-shell "a |& b | c"))))))
  (check-equal? (length (pipeline-commands pl)) 3)
  (check-equal? (pipeline-stderr-pipes pl) '(#t #f))
  ;; extended redirections
  (define cmd6
    (first-cmd (parse-shell "cmd <> f 3<& 0 2>&- >&2 <&3")))
  (define rs (simple-command-redirs cmd6))
  (check-equal? (map redir-kind rs) '(inout dup dup dup dup))
  (check-equal? (map redir-fd rs) '(0 3 2 1 0))
  (check-equal? (redir-target (car rs))
                (word-token (list (lit "f" #f))))
  (check-equal? (map redir-target (cdr rs)) '(0 -1 2 3)))

(test-case "leading env assignments separated from command words"
  (define lines (parse-shell "A=1 B=$X cmd arg"))
  (define cmd (first-cmd lines))
  (check-equal? (map car (simple-command-assignments cmd)) '("A" "B"))
  (check-equal? (map (λ (a) (word-token->display (cdr a)))
                     (simple-command-assignments cmd))
                '("1" "$X"))
  (check-equal? (map word-token->display (simple-command-words cmd))
                '("cmd" "arg"))
  ;; quoted = or assignment after command word is not an assignment
  (define cmd2 (first-cmd (parse-shell "echo A=1")))
  (check-equal? (simple-command-assignments cmd2) '())
  (define cmd3 (first-cmd (parse-shell "\"A=1\" cmd")))
  (check-equal? (simple-command-assignments cmd3) '())
  ;; standalone assignment is a valid assignment-only command
  (define cmd4 (first-cmd (parse-shell "A=1 B=two")))
  (check-equal? (map car (simple-command-assignments cmd4)) '("A" "B"))
  (check-equal? (simple-command-words cmd4) '()))

(test-case "command substitution tokens and incomplete detection"
  (define lines (parse-shell "echo $[echo hi] `echo bye`"))
  (define words (simple-command-words (first-cmd lines)))
  (define w1 (word-token-pieces (cadr words)))
  (define w2 (word-token-pieces (caddr words)))
  (check-equal? (length w1) 1)
  (check-true (cmdsub? (car w1)))
  (check-equal? (cmdsub-source (car w1)) "echo hi")
  (check-true (cmdsub-split? (car w1)))
  (check-true (cmdsub? (car w2)))
  (check-equal? (cmdsub-source (car w2)) "echo bye")
  ;; nested brackets and quoted ] inside $[...]
  (define l2 (parse-shell "echo $[echo [x] \"y]\"]"))
  (define pieces2 (word-token-pieces
                   (cadr (simple-command-words (first-cmd l2)))))
  (check-equal? (cmdsub-source (car pieces2)) "echo [x] \"y]\"")
  ;; quoted command substitution is marked non-splitting
  (define l3 (parse-shell "echo \"$[echo hi]\""))
  (define cmdsubs3
    (filter cmdsub?
            (word-token-pieces
             (cadr (simple-command-words (first-cmd l3))))))
  (check-equal? (length cmdsubs3) 1)
  (check-false (cmdsub-split? (car cmdsubs3)))
  ;; incomplete command substitutions
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "echo $[echo hi")
                #f))
  (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                (parse-shell "echo `echo hi")
                #f)))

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

(test-case "control flow, functions, case parsing"
  ;; if/elif/else AST
  (define if-cl (first-cmd
                 (parse-shell
                  "if true; then echo a; elif false; then echo b; else echo c; fi")))
  (check-true (if-command? if-cl))
  (check-equal? (length (if-command-branches if-cl)) 2)
  (check-true (pair? (if-command-else-lines if-cl)))
  ;; for with explicit words and default positional params
  (define for-cl (first-cmd (parse-shell "for x in a b; do echo $x; done")))
  (check-true (for-command? for-cl))
  (check-equal? (for-command-var for-cl) "x")
  (check-equal? (map word-token->display (for-command-words for-cl)) '("a" "b"))
  (define for-def (first-cmd (parse-shell "for x; do echo $x; done")))
  (check-equal? (for-command-words for-def) 'default)
  ;; while/until
  (define wh (first-cmd (parse-shell "while test 1 = 1; do break; done")))
  (check-true (while-command? wh))
  (check-equal? (while-command-kind wh) 'while)
  (define un (first-cmd (parse-shell "until true; do echo x; done")))
  (check-equal? (while-command-kind un) 'until)
  ;; case clauses and pattern alternation
  (define ca (first-cmd
              (parse-shell "case $x in a|b) echo ab;; c) echo c;; esac")))
  (check-true (case-command? ca))
  (check-equal? (length (case-command-clauses ca)) 2)
  (check-equal? (map (λ (p) (word-token->display p))
                     (car (car (case-command-clauses ca))))
                '("a" "b"))
  ;; function definitions in both forms
  (define fn1 (first-cmd (parse-shell "f() { echo hi; }")))
  (check-true (function-def? fn1))
  (check-equal? (function-def-name fn1) "f")
  (check-true (compound-command? (function-def-body fn1)))
  (define fn2 (first-cmd (parse-shell "function g { echo hi; }")))
  (check-true (function-def? fn2))
  (check-equal? (function-def-name fn2) "g")
  ;; standard parenthesized subshell also parses
  (define par (first-cmd (parse-shell "( echo hi )")))
  (check-true (compound-command? par))
  (check-equal? (compound-command-kind par) 'subshell)
  ;; incomplete constructs
  (for ([src (in-list '("if true; then echo hi"
                        "for x in a; do echo $x"
                        "while true; do :"
                        "case x in a) echo a;;"
                        "f() { echo hi"))])
    (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                  (parse-shell src)
                  #f))))
