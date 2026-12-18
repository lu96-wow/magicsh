#lang racket

;;; Unit tests for builtins, redirections, pipelines, sequencing and status.

(require rackunit
         racket/file
         racket/port
         "../../magicsh/shell/exec/adapter.rkt"
         "../../magicsh/shell/exec/program.rkt"
         "../../magicsh/shell/exec/expand.rkt"
         "../../magicsh/shell/state.rkt"
         "../../magicsh/shell/env.rkt"
         "../../magicsh/shell/control.rkt"
         "../../magicsh/shell/registry.rkt"
         "../../magicsh/shell/syntax/ast.rkt"
         "../../magicsh/shell/syntax/parser.rkt"
         "../../magicsh/shell/syntax/expand.rkt"
         "../../magicsh/shell/io.rkt"
         "../../magicsh/shell/command.rkt"
         "../../magicsh/shell/jobs/table.rkt"
         "../../magicsh/shell/jobs/select.rkt"
         "../../magicsh/shell/jobs/reap.rkt"
         "../../magicsh/shell/jobs/operations.rkt"
         "../../magicsh/shell/builtins/registry.rkt")

(define (run-with-string source [status 0])
  (define out (open-output-string))
  (define err (open-output-string))
  (define st
    (parameterize ([current-output-port out] [current-error-port err]
                   [current-shell-status status])
      (shell-execute-source! source status)))
  (values st (get-output-string out) (get-output-string err)))

(define tmpdir (make-temporary-directory "magicsh-test-~a"))
(define old-cwd (current-directory))
(dynamic-wind
  void
  (λ ()
    (current-directory tmpdir)

    (define (no-slash s) (regexp-replace #rx"/$" s ""))

(test-case "builtins echo/pwd/true/false/help"
      (let-values ([(st out err) (run-with-string "echo hello world")])
        (check-equal? st 0)
        (check-equal? out "hello world\n")
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo -n hi")])
        (check-equal? out "hi"))
      (let-values ([(st out err) (run-with-string "pwd")])
        (check-equal? st 0)
        (check-equal? (string-trim out) (no-slash (path->string (current-directory)))))
      (let-values ([(st out err) (run-with-string "true")]) (check-equal? st 0))
      (let-values ([(st out err) (run-with-string "false")]) (check-equal? st 1))
      (let-values ([(st out err) (run-with-string "help")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-true (string-contains? out "magicsh"))
        (check-true (string-contains? out "Ctrl+T"))
        (check-true (string-contains? out "echo"))
        (check-true (string-contains? out "config/prompt.rkt"))))

    (test-case "built-in work-path variable tracks cwd"
      (let-values ([(st out err) (run-with-string "echo ${work-path}")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-equal? (string-trim out)
                      (no-slash (path->string (current-directory))))))

    (test-case "environment and expansion"
      (putenv "MAGICSH_T1" "one")
      (putenv "MAGICSH_T2" "a  b")
      (let-values ([(st out err)
                    (run-with-string "echo $MAGICSH_T1 \"$MAGICSH_T2\" $MAGICSH_T2")])
        (check-equal? st 0)
        (check-equal? out "one a  b a b\n"))
      (let-values ([(st out err) (run-with-string "export FOO=bar; echo $FOO")])
        (check-equal? out "bar\n"))
      (let-values ([(st out err) (run-with-string "unset FOO; echo \"x$FOO\"")])
        (check-equal? out "x\n")))

    (test-case "command substitution and glob expansion"
      (let-values ([(st out err) (run-with-string "echo $[echo hi]")])
        (check-equal? st 0)
        (check-equal? out "hi\n")
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo `echo bye`")])
        (check-equal? st 0)
        (check-equal? out "bye\n")
        (check-equal? err ""))
      ;; quoted substitution keeps internal spaces; unquoted splits fields
      (let-values ([(st out err)
                    (run-with-string "echo \"$[echo \"a  b\"]\"")])
        (check-equal? st 0)
        (check-equal? out "a  b\n")
        (check-equal? err ""))
      (let-values ([(st out err)
                    (run-with-string "echo $[echo \"a  b\"]")])
        (check-equal? st 0)
        (check-equal? out "a b\n")
        (check-equal? err ""))
      ;; multi-command substitution: newline output splits into fields
      (let-values ([(st out err)
                    (run-with-string "echo $[echo one; echo two]")])
        (check-equal? st 0)
        (check-equal? out "one two\n")
        (check-equal? err ""))
      ;; substitution executes in current shell cwd/env
      (let-values ([(st out err)
                    (run-with-string "echo $[pwd]")])
        (check-equal? st 0)
        (check-equal? (string-trim out)
                      (no-slash (path->string (current-directory))))
        (check-equal? err ""))
      ;; glob expansion and quoting
      (for ([name (in-list '("g-a.txt" "g-b.txt" "g-c.md"))])
        (call-with-output-file (build-path tmpdir name)
          #:exists 'truncate/replace
          (λ (out) (display "" out))))
      (let-values ([(st out err) (run-with-string "echo g-*.txt")])
        (check-equal? st 0)
        (check-equal? out "g-a.txt g-b.txt\n")
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo \"g-*.txt\"")])
        (check-equal? st 0)
        (check-equal? out "g-*.txt\n")
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo g-*.zzz")])
        (check-equal? st 0)
        (check-equal? out "g-*.zzz\n")
        (check-equal? err ""))
      ;; unquoted variable expansion is globbed; quoted variable is literal
      (putenv "MAGICSH_GLOB" "g-*.txt")
      (let-values ([(st out err) (run-with-string "echo $MAGICSH_GLOB")])
        (check-equal? st 0)
        (check-equal? out "g-a.txt g-b.txt\n")
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo \"$MAGICSH_GLOB\"")])
        (check-equal? st 0)
        (check-equal? out "g-*.txt\n")
        (check-equal? err "")))

    (test-case "leading/per-command environment assignments"
      ;; standalone assignment persists in shell state
      (let-values ([(st out err) (run-with-string "FOO=bar; echo $FOO")])
        (check-equal? st 0)
        (check-equal? out "bar\n")
        (check-equal? err ""))
      ;; quoted value keeps spaces
      (let-values ([(st out err) (run-with-string "A=\"x y\"; echo \"$A\"")])
        (check-equal? st 0)
        (check-equal? out "x y\n")
        (check-equal? err ""))
      ;; assignment-looking argument after command word is an argument
      (let-values ([(st out err) (run-with-string "echo A=1")])
        (check-equal? st 0)
        (check-equal? out "A=1\n"))
      ;; temporary assignment is visible to child process but does not leak
      (let-values ([(st out err)
                    (run-with-string
                     "FOO=temp /bin/sh -c 'echo $FOO' > assign_out")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "assign_out"))
                      "temp\n"))
      (let-values ([(st out err) (run-with-string "echo $FOO")])
        (check-equal? st 0)
        (check-equal? out "bar\n"))
      ;; temporary assignment on a builtin does not leak; other mutations persist
      (let-values ([(st out err)
                    (run-with-string
                     "export BAR=old; BAR=new export BAZ=1; echo $BAR $BAZ")])
        (check-equal? st 0)
        (check-equal? out "old 1\n")
        (check-equal? err "")))

    (test-case "pipeline negation and extended fd redirections"
      ;; negation inverts status
      (let-values ([(st _out _err) (run-with-string "! true")])
        (check-equal? st 1))
      (let-values ([(st _out _err) (run-with-string "! false")])
        (check-equal? st 0))
      (let-values ([(st out err) (run-with-string "! echo hi")])
        (check-equal? st 1)
        (check-equal? out "hi\n")
        (check-equal? err ""))
      (let-values ([(st _out _err) (run-with-string "!!! false")])
        (check-equal? st 0))
      (let-values ([(st _out err) (run-with-string "! no_such_command_xyz")])
        (check-equal? st 0)
        (check-true (string-contains? err "command not found")))
      ;; 1>&2 and standalone >&2 route builtin output to stderr
      (let-values ([(st out err) (run-with-string "echo hi 1>&2")])
        (check-equal? st 0)
        (check-equal? out "")
        (check-equal? err "hi\n"))
      (let-values ([(st out err) (run-with-string "echo hi >&2")])
        (check-equal? st 0)
        (check-equal? out "")
        (check-equal? err "hi\n"))
      ;; close stdout for one command; next command still writes normally
      (let-values ([(st out err) (run-with-string "echo hi 1>&-; echo after")])
        (check-equal? st 0)
        (check-equal? out "after\n")
        (check-equal? err ""))
      ;; <> opens read/write file: external cat reads it, builtin writes it
      (call-with-output-file (build-path tmpdir "redir_in")
        #:exists 'truncate/replace
        (λ (o) (display "hello rw\n" o)))
      (let-values ([(st _out err)
                    (run-with-string "/bin/cat <> redir_in > redir_out")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-equal? (file->string (build-path tmpdir "redir_out"))
                      "hello rw\n"))
      (let-values ([(st _out err)
                    (run-with-string "echo builtin 1<> redir_builtin")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-equal? (file->string (build-path tmpdir "redir_builtin"))
                      "builtin\n")))

    (test-case "tilde expansion"
      (putenv "HOME" (path->string tmpdir))
      (let-values ([(st out err) (run-with-string "echo ~")])
        (check-equal? st 0)
        (check-equal? out (string-append (path->string tmpdir) "\n"))
        (check-equal? err ""))
      (let-values ([(st out err) (run-with-string "echo ~/sub/path")])
        (check-equal? st 0)
        (check-equal? out (string-append (path->string tmpdir) "/sub/path\n")))
      ;; quoted or mid-word tilde is literal
      (let-values ([(st out err) (run-with-string "echo \"~\" a~")])
        (check-equal? st 0)
        (check-equal? out "~ a~\n")))

    (test-case "groups and subshells"
      ;; group state persists
      (let-values ([(st out err)
                    (run-with-string "{ export GRP=1; }; echo $GRP")])
        (check-equal? st 0)
        (check-equal? out "1\n")
        (check-equal? err ""))
      ;; subshell state is isolated
      (let-values ([(st out err)
                    (run-with-string "[ export SUB=1; ]; echo \"x$SUB\"")])
        (check-equal? st 0)
        (check-equal? out "x\n")
        (check-equal? err ""))
      ;; group redirection
      (let-values ([(st _out err)
                    (run-with-string "{ echo a; echo b; } > grpout")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-equal? (file->string (build-path tmpdir "grpout"))
                      "a\nb\n"))
      ;; group and subshell as pipeline stages
      (let-values ([(st _out err)
                    (run-with-string "{ echo hi; } | /bin/cat > grpout2")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "grpout2"))
                      "hi\n"))
      (let-values ([(st _out err)
                    (run-with-string "[ echo sub ] | /bin/cat > grpout3")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "grpout3"))
                      "sub\n"))
      ;; negation works on compounds
      (let-values ([(st _out _err) (run-with-string "! { false; }")])
        (check-equal? st 0))
      (let-values ([(st _out _err) (run-with-string "! [ true ]")])
        (check-equal? st 1))
      ;; brace/bracket argument words are not compound delimiters
      (let-values ([(st out err) (run-with-string "echo {x} [xyz]*")])
        (check-equal? st 0)
        (check-equal? out "{x} [xyz]*\n")
        (check-equal? err "")))

    (test-case "cd updates PWD/OLDPWD"
      (define sub (build-path tmpdir "sub"))
      (make-directory sub)
      (let-values ([(st out err) (run-with-string "cd sub; pwd")])
        (check-equal? st 0)
        (check-equal? (string-trim out) (no-slash (path->string sub)))
        (check-equal? (getenv "PWD") (no-slash (path->string sub))))
      (let-values ([(st out err) (run-with-string "cd -; pwd")])
        (check-equal? st 0)
        (check-equal? (string-trim out) (no-slash (path->string tmpdir))))

    (test-case "|& pipes stdout and stderr together"
      ;; builtin stdout -> external cat
      (let-values ([(st _out err)
                    (run-with-string "echo hello |& /bin/cat > pipeerr1")])
        (check-equal? st 0)
        (check-equal? err "")
        (check-equal? (file->string (build-path tmpdir "pipeerr1"))
                      "hello\n"))
      ;; builtin stderr -> external cat
      (let-values ([(st _out err)
                    (run-with-string
                     "cd /no/such/dir |& /bin/cat > pipeerr2")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "pipeerr2"))
                      "cd: /no/such/dir: No such directory\n"))
      ;; external stdout+stderr -> external cat
      (let-values ([(st _out err)
                    (run-with-string
                     "/bin/sh -c 'echo O; echo E >&2' |& /bin/cat > pipeerr3")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "pipeerr3"))
                      "O\nE\n"))
      ;; plain | does not merge stderr
      (let-values ([(st _out err)
                    (run-with-string
                     "/bin/sh -c 'echo O; echo E >&2' 2> pipeerr4_err | /bin/cat > pipeerr4")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "pipeerr4"))
                      "O\n")
        (check-equal? (file->string (build-path tmpdir "pipeerr4_err"))
                      "E\n")))

    (test-case "builtin redirections and dup"
      (let-values ([(st out err) (run-with-string "echo first > f1")])
        (check-equal? st 0)
        (check-equal? out "")
        (check-equal? (file->string (build-path tmpdir "f1")) "first\n"))
      (run-with-string "echo second >> f1")
      (check-equal? (file->string (build-path tmpdir "f1")) "first\nsecond\n")
      (let-values ([(st out err) (run-with-string "cd /no/such/dir 2>&1")])
        (check-equal? st 1)
        (check-true (string-contains? out "No such directory"))
        (check-equal? err "")))

    (test-case "external commands and status"
      (let-values ([(st out err) (run-with-string "echo hi > ext1")])
        (check-equal? st 0))
      (let-values ([(st out err)
                    (run-with-string "/bin/echo external > ext2")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "ext2")) "external\n"))
      (let-values ([(st out err) (run-with-string "no_such_command_xyz")])
        (check-equal? st 127)
        (check-true (string-contains? err "command not found"))))

    (test-case "pipelines"
      (let-values ([(st out err)
                    (run-with-string "echo hello world | tr a-z A-Z > pipeout")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "pipeout")) "HELLO WORLD\n"))
      (let-values ([(st out err)
                    (run-with-string "/bin/echo one | /bin/cat | /usr/bin/tr a-z A-Z > pipe2")])
        (check-equal? st 0)
        (check-equal? (file->string (build-path tmpdir "pipe2")) "ONE\n"))
      ;; pipeline status is last command
      (let-values ([(st out err) (run-with-string "false | true")])
        (check-equal? st 0))
      (let-values ([(st out err) (run-with-string "true | false")])
        (check-equal? st 1)))

    (test-case "&& || ; and $?"
      (let-values ([(st out err) (run-with-string "false && echo no || echo yes")])
        (check-equal? st 0)
        (check-equal? out "yes\n"))
      (let-values ([(st out err) (run-with-string "true && echo yes; false; echo $?")])
        (check-equal? st 0)
        (check-equal? out "yes\n1\n")))

    (test-case "exit builtin"
      (define st
        (parameterize ([current-output-port (open-output-string)]
                       [current-error-port (open-output-string)])
          (with-handlers ([shell-exit? (λ (e) (shell-exit-code e))])
            (shell-execute-source! "exit 7")
            0)))
      (check-equal? st 7))

    (test-case "control flow if/for/while/until/case"
      (let-values ([(st out err)
                    (run-with-string
                     "if false; then echo no; elif true; then echo yes; else echo no; fi")])
        (check-equal? st 0)
        (check-equal? out "yes\n")
        (check-equal? err ""))
      (let-values ([(st out err)
                    (run-with-string "for x in a b c; do echo x=$x; done")])
        (check-equal? st 0)
        (check-equal? out "x=a\nx=b\nx=c\n"))
      (let-values ([(st out err)
                    (run-with-string
                     "for x in 1 2 3; do if test $x = 2; then continue; fi; echo $x; done")])
        (check-equal? st 0)
        (check-equal? out "1\n3\n"))
      (let-values ([(st out err)
                    (run-with-string
                     "for x in 1 2; do for y in a b; do echo $x$y; break 2; done; done")])
        (check-equal? st 0)
        (check-equal? out "1a\n"))
      (let-values ([(st out err)
                    (run-with-string
                     "set -- a b c; while test $# -gt 0; do echo $1; shift; done")])
        (check-equal? st 0)
        (check-equal? out "a\nb\nc\n"))
      (let-values ([(st out err)
                    (run-with-string
                     "set -- a b; until test $# -eq 0; do echo $1; shift; done")])
        (check-equal? st 0)
        (check-equal? out "a\nb\n"))
      ;; redirection on a compound control command
      (let-values ([(st out err)
                    (run-with-string "if true; then echo redir; fi > if_redir")])
        (check-equal? st 0)
        (check-equal? out "")
        (check-equal? (file->string (build-path tmpdir "if_redir")) "redir\n"))
      ;; case statement, alternation, wildcard
      (let-values ([(st out err)
                    (run-with-string
                     "for x in a b c; do case $x in a|b) echo AB;; *) echo OTHER;; esac; done")])
        (check-equal? st 0)
        (check-equal? out "AB\nAB\nOTHER\n"))
      (let-values ([(st out err)
                    (run-with-string "case abc in a*) echo A;; *) echo other;; esac")])
        (check-equal? out "A\n")))

    (test-case "positional parameters and test/colon builtins"
      (let-values ([(st out err)
                    (run-with-string "set -- one two; echo $# $1 $2 $@ $*")])
        (check-equal? st 0)
        (check-equal? out "2 one two one two one two\n"))
      (let-values ([(st out err)
                    (run-with-string "set -- a b c; shift 2; echo $# $1")])
        (check-equal? st 0)
        (check-equal? out "1 c\n"))
      (let-values ([(st out err)
                    (run-with-string "set -- a; shift 2; echo $?")])
        (check-equal? st 0)
        (check-equal? out "1\n"))
      (let-values ([(st out err)
                    (run-with-string
                     "test 1 -lt 2 && :; test a = b || test -n x; echo $?")])
        (check-equal? st 0)
        (check-equal? out "0\n"))
      (let-values ([(st _out err) (run-with-string "test 1 -gt 2")])
        (check-equal? st 1))
      (let-values ([(st out err) (run-with-string "set --")])
        (check-equal? st 0)
        (check-equal? out "")))

    (test-case "functions, return, source and eval"
      (let-values ([(st out err)
                    (run-with-string "f_test1() { echo hi $1 $#; }; f_test1 world")])
        (check-equal? st 0)
        (check-equal? out "hi world 1\n"))
      ;; functions persist across shell inputs
      (let-values ([(st out err) (run-with-string "f_test1 again")])
        (check-equal? st 0)
        (check-equal? out "hi again 1\n"))
      (let-values ([(st out err)
                    (run-with-string "f_test2() { return 7; }; f_test2; echo $?")])
        (check-equal? out "7\n"))
      ;; positional parameters are scoped to function calls
      (let-values ([(st out err)
                    (run-with-string
                     "f_test3() { set -- inner; echo in=$1; }; set -- outer; f_test3 x; echo out=$1")])
        (check-equal? out "in=inner\nout=outer\n"))
      ;; source with temporary arguments and persistent env changes
      (call-with-output-file (build-path tmpdir "src_test.sh")
        #:exists 'truncate/replace
        (λ (o)
          (display "echo sourced $1\nexport MAGICSH_SRC_VAR=yes\n" o)))
      (let-values ([(st out err)
                    (run-with-string
                     "set -- a b; source src_test.sh x y; echo after $# $1 $2 $MAGICSH_SRC_VAR")])
        (check-equal? st 0)
        (check-equal? out "sourced x\nafter 2 a b yes\n"))
      ;; eval executes in current state
      (let-values ([(st out err)
                    (run-with-string "eval 'export MAGICSH_EVAL_VAR=ok'; echo $MAGICSH_EVAL_VAR")])
        (check-equal? st 0)
        (check-equal? out "ok\n"))
      ;; return inside eval inside function returns from function
      (let-values ([(st out err)
                    (run-with-string
                     "f_test4() { eval 'return 3'; echo no; }; f_test4; echo $?")])
        (check-equal? out "3\n")))

    (test-case "parse incomplete propagates"
      (check-true (with-handlers ([shell-incomplete? (λ (e) #t)])
                    (run-with-string "echo \"abc")
                    #f)))))
  (λ ()
    (current-directory old-cwd)
    (with-handlers ([exn? void]) (delete-directory/files tmpdir))))

;; ── composable command IO / custom command tests ──────────────────────

(define (run-source-with-io st source input-str commands)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string input-str) out err))
  (define-values (st* status)
    (shell-run-source st source io commands))
  (values st* status (get-output-string out) (get-output-string err)))

(test-case "custom command-lambda with input/output lambdas"
  (define upcase
    (command-lambda
     "upcase"
     (λ (args in out)
       (let loop ()
         (define chunk (in))
         (unless (eof-object? chunk)
           (out (string-upcase (if (bytes? chunk)
                                   (bytes->string/utf-8 chunk)
                                   chunk)))
           (loop)))
       0)))
  (define commands
    (commands+ builtin-commands (make-command-table (list upcase))))
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  ;; builtin -> custom command through composed IO endpoints
  (define-values (st status)
    (shell-run-source (initial-shell-state)
                      "echo hello world | upcase"
                      io commands))
  (check-equal? status 0)
  (check-equal? (get-output-string out) "HELLO WORLD\n")
  ;; custom command can also read from injected input io
  (define out2 (open-output-string))
  (define io2 (io-ports (open-input-string "abc") out2 (open-output-string)))
  (define-values (_st status2)
    (shell-run-source (initial-shell-state) "upcase" io2 commands))
  (check-equal? status2 0)
  (check-equal? (get-output-string out2) "ABC"))

(test-case "command-lambda supports stderr and declarative override"
  (define oops
    (command-lambda
     "oops"
     (λ (args in out err)
       (out "out")
       (err "err\n")
       3)))
  (define custom-echo
    (command-lambda
     "echo"
     (λ (args in out)
       (out "custom\n")
       0)))
  (define commands
    (commands+ builtin-commands
               (make-command-table (list oops custom-echo))))
  ;; later table overrides builtin echo
  (define-values (st status out err)
    (run-source-with-io (initial-shell-state) "echo hi" "" commands))
  (check-equal? status 0)
  (check-equal? out "custom\n")
  ;; stderr routing
  (define-values (st2 status2 out2 err2)
    (run-source-with-io (initial-shell-state) "oops" "" commands))
  (check-equal? status2 3)
  (check-equal? out2 "out")
  (check-equal? err2 "err\n"))

(test-case "shell-run-source keeps explicit state and supports env lookup"
  (define st0 (initial-shell-state))
  (define env (shell-state-env st0))
  (define st1 (shell-state (hash-set env "MAGICSH_IO_VAR" "v")
                           (shell-state-cwd st0) 0))
  (define-values (st2 status out err)
    (run-source-with-io st1 "echo $MAGICSH_IO_VAR" "" builtin-commands))
  (check-equal? status 0)
  (check-equal? out "v\n")
  (check-equal? (shell-state-ref st2 "MAGICSH_IO_VAR") "v"))

(test-case "background jobs, jobs/wait, stop/bg/kill"
  ;; background + jobs + wait
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define-values (st1 status1 out1 err1)
      (run-source-with-io (initial-shell-state) "sleep 0.15 &" "" builtin-commands))
    (check-equal? status1 0)
    (check-true (string-contains? out1 "[1]"))
    (define-values (st2 status2 out2 err2)
      (run-source-with-io st1 "jobs" "" builtin-commands))
    (check-equal? status2 0)
    (check-true (string-contains? out2 "Running"))
    (check-true (string-contains? out2 "sleep 0.15"))
    (define-values (st3 status3 out3 err3)
      (run-source-with-io st2 "wait" "" builtin-commands))
    (check-equal? status3 0)
    (define-values (st4 status4 out4 err4)
      (run-source-with-io st3 "jobs" "" builtin-commands))
    (check-equal? status4 0)
    (check-false (string-contains? out4 "Running")))

  ;; STOP -> jobs Stopped -> bg Running -> kill -> wait cleanup
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define-values (s1 r1 o1 e1)
      (run-source-with-io (initial-shell-state) "sleep 5 &" "" builtin-commands))
    (check-equal? r1 0)
    (define-values (s2 r2 o2 e2)
      (run-source-with-io s1 "kill -STOP %1" "" builtin-commands))
    (check-equal? r2 0)
    (define-values (s3 r3 o3 e3)
      (run-source-with-io s2 "jobs" "" builtin-commands))
    (check-true (string-contains? o3 "Stopped"))
    (define-values (s4 r4 o4 e4)
      (run-source-with-io s3 "bg %1" "" builtin-commands))
    (check-equal? r4 0)
    (check-true (string-contains? o4 "&"))
    (define-values (s5 r5 o5 e5)
      (run-source-with-io s4 "jobs" "" builtin-commands))
    (check-true (string-contains? o5 "Running"))
    (define-values (s6 r6 o6 e6)
      (run-source-with-io s5 "kill -KILL %1" "" builtin-commands))
    (check-equal? r6 0)
    (sleep 0.05)
    (define-values (s7 r7 o7 e7)
      (run-source-with-io s6 "wait %1" "" builtin-commands))
    (check-equal? r7 137))

  ;; fg a background external job waits and removes it
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define-values (f1 fr1 fo1 fe1)
      (run-source-with-io (initial-shell-state) "sleep 0.05 &" "" builtin-commands))
    (define-values (f2 fr2 fo2 fe2)
      (run-source-with-io f1 "fg %1" "" builtin-commands))
    (check-equal? fr2 0)
    (define-values (f3 fr3 fo3 fe3)
      (run-source-with-io f2 "jobs" "" builtin-commands))
    (check-false (string-contains? fo3 "sleep 0.05"))))
