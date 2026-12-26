#lang racket

;;; Tests for the complete shell syntax layer: lexer/parser/AST, expansion,
;;; redirections, pipelines, control flow, functions, source/eval.

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/string
         "../magicsh/ast/model.rkt"
         "../magicsh/ast/io.rkt"
         "../magicsh/syntax/parser.rkt"
         "../magicsh/posix/pattern.rkt"
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/fd.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/runner.rkt")

(define (capture-run cfg rt rctx source
                     #:host [host default-host]
                     #:input [input ""])
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string input) out err))
  (define-values (cfg* rt* status effects)
    (run-source cfg rt rctx source #:io io #:host host))
  (values cfg* rt* status effects
          (get-output-string out)
          (get-output-string err)))

(define (make-test-env cwd)
  (initial-runtime-env #:cwd cwd
                       #:env (hash "PATH" "/usr/bin:/bin:/usr/local/bin"
                                   "HOME" cwd)))

;; ── parser / AST tests ────────────────────────────────────────────────

(test-case "parser handles full shell syntax"
  (define prog
    (parse-shell
     (string-append
      "FOO=bar echo hi >out 2>&1 && ! false | cat\n"
      "{ echo a; echo b; } |& tr a-z A-Z\n"
      "(cd /tmp; pwd)\n"
      "if test 1 = 2; then echo no; elif test 1 = 1; then echo yes; else echo no; fi\n"
      "for x in a b; do echo $x; done\n"
      "while false; do echo no; done\n"
      "until true; do echo no; done\n"
      "case $x in foo|bar) echo f;; *) echo other;; esac\n"
      "greet() { echo hi; }\n"
      "function bye { echo bye; }\n"
      "echo done &\n")))
  (check-true (list? prog))
  (check-true (>= (length prog) 10))
  (define first-cl (car prog))
  (check-equal? (length (command-line-items first-cl)) 2)
  (define first-pl (cdar (command-line-items first-cl)))
  (check-true (pipeline? first-pl))
  (define first-cmd (car (pipeline-commands first-pl)))
  (check-true (simple-command? first-cmd))
  (check-equal? (length (simple-command-assignments first-cmd)) 1)
  (check-equal? (length (simple-command-redirs first-cmd)) 2)
  ;; background line
  (define last-cl (last prog))
  (check-true (command-line-background? last-cl)))

(test-case "parser reports incomplete input"
  (for ([src (in-list '("echo \"abc"
                        "echo hi |"
                        "echo hi >"
                        "if true; then echo x"
                        "for i in 1 2; do echo $i"
                        "echo $(echo hi"
                        "cat <<EOF\nbody\n"
                        "echo $((1+2"
                        "((1+2"))])
    (check-exn shell-incomplete?
               (λ () (parse-shell src)))))

(test-case "AST serialization roundtrips"
  (define ast
    (car (parse-shell
          "for x in a b; do if test $x = a; then echo one >out; else (echo two |& cat); fi; done")))
  (define ast* (sexpr->ast (ast->sexpr ast)))
  (check-equal? ast* ast))

;; ── expansion / execution tests ───────────────────────────────────────

(test-case "quotes, positional parameters, variables, status, and/or"
  (define tmp (path->string (make-temporary-file "magicsh-syn-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx out err)
        (capture-run
         default-config-env rt0 rctx
         "set -- one two 'three four'; echo \"$#:$1:$2:$3\"; echo $@; echo $*"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "3:one:two:three four\none two three four\none two three four\n")

      (define-values (_c _r st2 _f out2 err2)
        (capture-run default-config-env rt0 rctx
                     "false; echo $?; false && echo no || echo yes; ! true"))
      (check-equal? st2 1)
      (check-equal? err2 "")
      (check-equal? out2 "1\nyes\n"))
    (λ () (delete-directory/files tmp))))

(test-case "assignments: standalone persists, prefix is temporary"
  (define tmp (path->string (make-temporary-file "magicsh-asg-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      ;; prefix assignment does not dirty config-env and does not affect
      ;; expansion of the same command line (POSIX behavior)
      (define-values (cfg1 rt1 st1 _fx1 out1 err1)
        (capture-run default-config-env rt0 rctx "FOO=bar echo $FOO"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "\n")
      (check-true (config-env=? cfg1 default-config-env))
      (check-equal? rt1 rt0)

      ;; prefix assignment is exported to an external child process
      (define-values (_cfg2 _rt2 st2 _fx2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "FOO=bar sh -c 'echo $FOO'"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "bar\n")

      ;; standalone assignment updates config-env vars
      (define-values (cfg3 rt3 st3 _fx3 out3 err3)
        (capture-run default-config-env rt0 rctx "FOO=bar; echo $FOO"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "bar\n")
      (check-equal? (config-env-var cfg3 "FOO") "bar")
      (check-false (config-env-exported? cfg3 "FOO"))
      (check-equal? rt3 rt0))
    (λ () (delete-directory/files tmp))))

(test-case "command substitution runs in isolated subshell"
  (define tmp (path->string (make-temporary-file "magicsh-cmdsub-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx out err)
        (capture-run default-config-env rt0 rctx
                     "echo $(echo hi)-`echo bye`; echo $(echo $(echo deep))"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "hi-bye\ndeep\n")

      (define-values (cfg2 _rt2 st2 _fx2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "set +o warn-overrides; X=old; echo $(X=new; echo $X); echo $X"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "new\nold\n")
      (check-equal? (config-env-var cfg2 "X") "old"))
    (λ () (delete-directory/files tmp))))

(test-case "glob and tilde expansion use runtime cwd/env"
  (define tmp (path->string (make-temporary-file "magicsh-glob-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file (build-path tmp "a.txt") (λ () (display "a")))
      (with-output-to-file (build-path tmp "b.txt") (λ () (display "b")))
      (with-output-to-file (build-path tmp "c.md") (λ () (display "c")))
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define process-cwd-before (current-directory))
      (define-values (_cfg _rt status _fx out err)
        (capture-run default-config-env rt0 rctx
                     "echo *.txt; echo '*.txt'; echo ~; echo ~/a.txt"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out
                    (string-append "a.txt b.txt\n*.txt\n"
                                   tmp "\n"
                                   tmp "/a.txt\n"))
      (check-equal? (current-directory) process-cwd-before))
    (λ () (delete-directory/files tmp))))

(test-case "redirections for builtins, compounds, and externals"
  (define tmp (path->string (make-temporary-file "magicsh-redir-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "echo hi > out.txt; echo more >> out.txt"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "")
      (check-equal? (file->string (build-path tmp "out.txt")) "hi\nmore\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx "cat < out.txt"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "hi\nmore\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "nosuchcmd 2> err.txt; echo after"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "after\n")
      (check-true (regexp-match? #rx"command not found"
                                 (file->string (build-path tmp "err.txt"))))

      (define-values (_c4 _r4 _st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx "echo oops 1>&2"))
      (check-equal? out4 "")
      (check-equal? err4 "oops\n")

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "{ echo a; echo b; } > group.txt"))
      (check-equal? st5 0)
      (check-equal? out5 "")
      (check-equal? err5 "")
      (check-equal? (file->string (build-path tmp "group.txt")) "a\nb\n"))
    (λ () (delete-directory/files tmp))))

(test-case "pipelines between builtins and external commands"
  (define tmp (path->string (make-temporary-file "magicsh-pipe-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "echo hello | tr a-z A-Z"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "HELLO\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "echo abc | tr a-z A-Z | cat"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "ABC\n")

      ;; |& pipes stderr of the failing stage into the next stage
      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "nosuchcmd |& cat"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-true (regexp-match? #rx"command not found" out3)))
    (λ () (delete-directory/files tmp))))

(test-case "if/elif/else, for, while/until, break/continue, case"
  (define tmp (path->string (make-temporary-file "magicsh-ctrl-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run
         default-config-env rt0 rctx
         "if test 1 = 2; then echo no; elif test 1 = 1; then echo yes; else echo no; fi"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "yes\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "set +o warn-overrides; for x in a b c; do echo $x; done"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "a\nb\nc\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "set +o warn-overrides; set -- p q; for x; do echo $x; done"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "p\nq\n")

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run
         default-config-env rt0 rctx
         "set +o warn-overrides; for x in 1 2 3 4; do if test $x = 2; then continue; fi; if test $x = 4; then break; fi; echo $x; done"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "1\n3\n")

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "until true; do echo no; done; while false; do echo no; done"))
      (check-equal? st5 0)
      (check-equal? err5 "")
      (check-equal? out5 "")

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run
         default-config-env rt0 rctx
         "set +o warn-overrides; for x in foo bar baz; do case $x in f*) echo F;; bar|baz) echo B;; esac; done"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-equal? out6 "F\nB\nB\n"))
    (λ () (delete-directory/files tmp))))

(test-case "shell functions, return, positional restore, snapshot roundtrip"
  (define tmp (path->string (make-temporary-file "magicsh-fn-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg1 _rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "greet() { echo hello $1; }; set -- outer; greet world; echo $1"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "hello world\nouter\n")
      (check-true (config-env-has-def? cfg1 'greet))
      (check-true (config-env-has-binding? cfg1 "greet"))
      (define spec (config-env-command-spec cfg1 "greet"))
      (check-equal? (command-spec-kind spec) 'shell-function)

      ;; return unwinds only the function, preserving status
      (define-values (_cfg2 _rt2 st2 _f2 out2 err2)
        (capture-run cfg1 rt0 rctx
                     "f() { echo a; return 3; echo b; }; f; echo $?; f"))
      (check-equal? st2 3)
      (check-equal? err2 "")
      (check-equal? out2 "a\n3\na\n")

      ;; snapshot preserves serializable function AST
      (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
      (define-values (_cfg3 _rt3 st3 _f3 out3 err3)
        (capture-run restored rt0 (make-racket-context) "greet restored"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "hello restored\n"))
    (λ () (delete-directory/files tmp))))

(test-case "subshell vs group isolation"
  (define tmp (path->string (make-temporary-file "magicsh-sub-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg1 _rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "set +o warn-overrides; X=old; (X=new; cd /; echo $X; pwd); echo $X; pwd"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 (string-append "new\n/\nold\n" tmp "\n"))
      (check-equal? (config-env-var cfg1 "X") "old")

      (define-values (_cfg2 _rt2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx "{ X=new; }; echo $X"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "new\n"))
    (λ () (delete-directory/files tmp))))

(test-case "source and eval run in current shell state"
  (define tmp (path->string (make-temporary-file "magicsh-src-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file (build-path tmp "script.sh")
        (λ ()
          (display "echo sourced $1\n")
          (display "X=fromfile\n")))
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg1 _rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "set -- caller; source script.sh arg1; echo $1; echo $X"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "sourced arg1\ncaller\nfromfile\n")
      (check-equal? (config-env-var cfg1 "X") "fromfile")

      (define-values (_cfg2 _rt2 st2 _f2 out2 err2)
        (capture-run cfg1 rt0 rctx "eval 'echo evaled $X'"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "evaled fromfile\n"))
    (λ () (delete-directory/files tmp))))

(test-case "positional shift and test builtins"
  (define tmp (path->string (make-temporary-file "magicsh-pos-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx out err)
        (capture-run default-config-env rt0 rctx
                     "set -- a b c; shift 2; echo $#:$1; test 1 = 1"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "1:c\n")
      (define-values (_c2 _r2 status2 _f2 _out2 err2)
        (capture-run default-config-env rt0 rctx "test 1 = 2"))
      (check-equal? status2 1)
      (check-equal? err2 ""))
    (λ () (delete-directory/files tmp))))

(test-case "background syntax parses and returns immediately"
  (define tmp (path->string (make-temporary-file "magicsh-bg-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx _out err)
        (capture-run default-config-env rt0 rctx "true &"))
      (check-equal? status 0)
      (check-equal? err ""))
    (λ () (delete-directory/files tmp))))

;; ── POSIX/bash subset additions ───────────────────────────────────────

(test-case "ANSI-C quoting and modern command substitution"
  (define tmp (path->string (make-temporary-file "magicsh-ansi-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     "echo $'a\\nb'; echo $(echo hi)-$(echo $(echo deep))"))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out "a\nb\nhi-deep\n"))
    (λ () (delete-directory/files tmp))))

(test-case "parameter expansion operators, IFS, and quoted positional params"
  (define tmp (path->string (make-temporary-file "magicsh-param-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "set +o warn-overrides; x=hello.wor; echo ${x:-none}:${y:-def}:${#x}:"
          "${x%.*}:${x%%.*}:${x#*.}:${x##*.}:${x:1:3}\n"
          "set -- one two; for a in \"$@\"; do echo \"<$a>\"; done\n"
          "IFS=:; z='a::b'; set -- $z; echo $#:$1:$2:$3; "
          "echo \"$*\"; IFS=; echo \"$*\"")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out
                    (string-append
                     "hello.wor:def:9:hello:hello:wor:wor:ell\n"
                     "<one>\n<two>\n"
                     "3:a::b\n"
                     "a::b\n"
                     "ab\n")))
    (λ () (delete-directory/files tmp))))

(test-case "POSIX pattern matching edge cases"
  (define tmp (path->string (make-temporary-file "magicsh-pat-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define pattern-cases
        '(("[[:alpha:]]" "x" #t)
          ("[[:digit:]]" "7" #t)
          ("[[:digit:]]" "x" #f)
          ("[[:space:]]" " " #t)
          ("[[:alpha:]-]" "-" #t)
          ("[]a]" "]" #t)
          ("[]a]" "b" #f)
          ("[!a]" "b" #t)
          ("[!a]" "a" #f)
          ("[^a]" "b" #t)
          ("[a-]" "-" #t)
          ("[-a]" "-" #t)
          ("[a-z]" "m" #t)
          ("[a-z]" "M" #f)
          ("\\*" "*" #t)
          ("\\*" "a" #f)
          ("[" "[" #t)
          ("a*b" "a\nb" #t)))
      (for ([row (in-list pattern-cases)])
        (check-equal? (glob-match? (car row) (cadr row)) (caddr row)
                      (format "pattern ~s against ~s" (car row) (cadr row))))
      (define-values (_c _r st _f out err)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "v=abc123; case $v in [[:alpha:]]*) echo A;; *) echo N;; esac\n"
          "case ']' in []a]) echo RB;; *) echo no;; esac\n"
          "case '7' in [[:digit:]]) echo D;; *) echo no;; esac\n"
          "case '-' in [a-]) echo H;; *) echo no;; esac\n"
          "w=foo.tar.gz; echo ${w%.*} ${w%%.*} ${w#*.} ${w##*.}\n")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out "A\nRB\nD\nH\nfoo.tar foo tar.gz gz\n"))
    (λ () (delete-directory/files tmp))))

(test-case "test/bracket and compound redirections &> >|"
  (define tmp (path->string (make-temporary-file "magicsh-redir2-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file (build-path tmp "exists") (λ () (display "x")))
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     (string-append
                      "[ -f exists ] && echo yes\n"
                      "echo out >| clipped; echo err 1>&2 &> both; "
                      "cat both; cat clipped")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out "yes\nerr\nout\n"))
    (λ () (delete-directory/files tmp))))

(test-case "heredoc and here-string expansion"
  (define tmp (path->string (make-temporary-file "magicsh-hd-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "X=world\n"
          "cat <<EOF\nhello $X $(echo ok)\nEOF\n"
          "cat <<'EOF'\nraw $X\nEOF\n"
          "cat <<-EOF\n\tindented\n\tEOF\n"
          "cat <<< \"str:$X\"\n"
          "cat <<EOF | tr a-z A-Z\npipe\nEOF\n")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out
                    (string-append
                     "hello world ok\n"
                     "raw $X\n"
                     "indented\n"
                     "str:world\n"
                     "PIPE\n")))
    (λ () (delete-directory/files tmp))))

(test-case "arithmetic expansion, command, and arithmetic for"
  (define tmp (path->string (make-temporary-file "magicsh-arith-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg _r st _f out err)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "set +o warn-overrides; echo $((1+2*3)) $[4+5] $((1 ? 2 : 3))\n"
          "x=1; ((x+=4)); echo $? $x\n"
          "((1==2)); echo $?\n"
          "for ((i=0; i<4; i++)); do if ((i==1)); then continue; fi; "
          "if ((i==3)); then break; fi; echo -n $i; done; echo")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out "7 9 2\n0 5\n1\n02\n")
      (check-equal? (config-env-var cfg "x") "5")
      (check-equal? (config-env-var cfg "i") "3"))
    (λ () (delete-directory/files tmp))))

(test-case "AST serialization for arithmetic/heredoc nodes"
  (define ast
    (car (parse-shell
          "for ((i=0; i<2; i++)); do cat <<EOF; done\nhi\nEOF\n")))
  (check-equal? (sexpr->ast (ast->sexpr ast)) ast)
  (define ast2 (car (parse-shell "((x+1))")))
  (check-equal? (sexpr->ast (ast->sexpr ast2)) ast2))


;; ── parser state + mixed common syntax regressions ────────────────────

(test-case "parser state regressions: function keyword, bang words, case, nested cmdsub"
  ;; `function NAME {}` must keep command position after the name so `{` is a
  ;; group opener, not a stray word/line.
  (define prog-fn (parse-shell "function bye { echo bye; }"))
  (check-equal? (length prog-fn) 1)
  (define fn-cmd (car (pipeline-commands
                       (cdar (command-line-items (car prog-fn))))))
  (check-true (function-def? fn-cmd))
  (check-equal? (function-def-name fn-cmd) "bye")

  ;; `!` is negation only as its own reserved word; `!foo` is a command name.
  (define prog-bang (parse-shell "!false"))
  (define bang-cmd (car (pipeline-commands
                         (cdar (command-line-items (car prog-bang))))))
  (check-false (simple-command-negated? bang-cmd))
  (define bang-word (car (simple-command-words bang-cmd)))
  (define bang-text
    (apply string-append
           (for/list ([p (in-list (word-token-pieces bang-word))])
             (if (lit? p) (lit-text p) ""))))
  (check-equal? bang-text "!false")
  (define prog-neg (parse-shell "! false"))
  (define neg-cmd (car (pipeline-commands
                        (cdar (command-line-items (car prog-neg))))))
  (check-true (simple-command-negated? neg-cmd))

  ;; Newlines after `;;` between case clauses are accepted.
  (define prog-case
    (parse-shell "case x in\n a) echo A;;\n b) echo B;;\nesac"))
  (check-equal? (length prog-case) 1)
  (define case-cmd (car (pipeline-commands
                         (cdar (command-line-items (car prog-case))))))
  (check-true (case-command? case-cmd))
  (check-equal? (length (case-command-clauses case-cmd)) 2)

  ;; Command substitution boundary scanner handles case patterns `)` and
  ;; here-document bodies containing `)`.
  (check-true (list? (parse-shell
                      "echo $(case x in x) echo yes;; *) echo no;; esac)")))
  (check-true (list? (parse-shell
                      "x=$(cat <<EOF\n)\nEOF\n)\necho \"$x\""))))

(test-case "mixed common syntax: functions, case, heredoc, cmdsub, loops"
  (define tmp (path->string (make-temporary-file "magicsh-mixed-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg _rt st _fx out err)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "set +o warn-overrides\n"
          "function pick {\n"
          "  case $1 in\n"
          "    a|b) echo \"AB:$1\" > \"$2\";;\n"
          "    *) echo other;;\n"
          "  esac\n"
          "}\n"
          "pick b picked.txt\n"
          "cat picked.txt | tr a-z A-Z\n"
          "echo \"sub:$(case x in x) echo yes;; *) echo no;; esac)\"\n"
          "echo \"$(cat <<EOF\n)\nEOF\n)\"\n"
          "n=0\n"
          "while read line; do n=$((n+1)); echo \"$n:$line\"; done <<EOF\n"
          "one\n"
          "two\n"
          "EOF\n"
          "cat > lines.txt <<EOF\n"
          "fa\n"
          "fb\n"
          "EOF\n"
          "while read line; do echo \"F:$line\"; done < lines.txt\n"
          "echo pipe | # comment between pipe stages\n"
          "  cat\n")))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out
                    (string-append
                     "AB:B\n"
                     "sub:yes\n"
                     ")\n"
                     "1:one\n2:two\n"
                     "F:fa\nF:fb\n"
                     "pipe\n"))
      (check-true (config-env-has-binding? cfg "pick"))
      (check-equal? (config-env-var cfg "n") "2"))
    (λ () (delete-directory/files tmp))))

;; ── IR version / POSIX profile ────────────────────────────────────────

(test-case "versioned canonical IR roundtrip includes direct-command"
  (define ast (parse-shell "echo hi >out"))
  (define ir (ast->sexpr ast))
  (check-true (and (pair? ir) (eq? (car ir) 'ir)))
  (check-equal? (sexpr->ast ir) ast)
  (define dc (direct-command "prog" '("a" "b") #f "prog" '()))
  (check-equal? (sexpr->ast (ast->sexpr dc)) dc))

(test-case "parser accepts implemented syntax and rejects unimplemented constructs"
  (for ([good (in-list '("echo $'x'"
                         "echo hi &> out"
                         "a |& b"
                         "cat <<< x"
                         "echo $[1+1]"
                         "for ((i=0; i<2; i++)); do echo $i; done"
                         "function f { echo hi; }"
                         "x=1; echo $(echo hi) $((1+2)) ${x:-d} ${x:1:2} >| out"
                         "cat <<EOF\nhi\nEOF\n"
                         "a; b &"
                         "a && b &"
                         "a || b &"))])
    (check-true (list? (parse-shell good)) good))
  ;; Constructs the runtime does not implement fail at parse time instead of
  ;; being accepted and rejected only during execution.
  (for ([bad (in-list '("echo ${x/a/b}"
                        "echo ${x//a/b}"))])
    (check-exn exn:fail?
               (λ () (parse-shell bad))
               bad)))


(test-case "structured param IR, expansion side effects, dynamic dup target"
  (define ast
    (car (parse-shell "echo ${x:=hello} ${y#*.} ${#z} ${u:1:2}")))
  (check-equal? (sexpr->ast (ast->sexpr ast)) ast)
  (define tmp (path->string (make-temporary-file "magicsh-param-ir-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "unset x; echo ${x:=hello}; echo $x"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "hello\nhello\n")
      (check-equal? (config-env-var cfg1 "x") "hello")

      (define-values (cfg2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "echo $((n=4)); echo $n"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "4\n4\n")
      (check-equal? (config-env-var cfg2 "n") "4")

      (define-values (cfg3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "unset x; echo ${x=world}; echo $x"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "world\nworld\n")
      (check-equal? (config-env-var cfg3 "x") "world")

      (define-values (_cfg4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx "fd=2; echo hi >&$fd"))
      (check-equal? st4 0)
      (check-equal? out4 "")
      (check-equal? err4 "hi\n"))
    (λ () (delete-directory/files tmp))))


(test-case "nested cmdsub/heredoc IR and pipeline subshell isolation"
  (define ast
    (parse-shell
          "echo $(echo hi) ${x#*.}
cat <<EOF
$(echo body)
EOF
"))
  (define ir (ast->sexpr ast))
  (check-equal? (sexpr->ast ir) ast)
  (define ir-text (format "~s" ir))
  (check-true (string-contains? ir-text "cmdsub"))
  (check-true (string-contains? ir-text "program"))
  (check-true (string-contains? ir-text "target-heredoc"))

  (define tmp (path->string (make-temporary-file "magicsh-ir2-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "cat <<EOF
$(echo body)-${x:=hd}
EOF
echo $(echo ok)"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "body-hd\nok\n")

      ;; Multi-stage pipeline stages run in subshell environments; expansion
      ;; assignments/prefix assignments inside pipeline do not leak.
      (define-values (cfg2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "unset x; echo ${x:=2} | cat; echo \"<${x:-unset}>\""))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "2\n<unset>\n")
      (check-false (config-env-has-var? cfg2 "x"))

      ;; Single-stage command still persists expansion assignments.
      (define-values (cfg3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "unset y; echo ${y:=3}; echo $y"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "3\n3\n")
      (check-equal? (config-env-var cfg3 "y") "3"))
    (λ () (delete-directory/files tmp))))


(test-case "shell fd table, persistent exec redirection, nested fd inheritance"
  (define tmp (path->string (make-temporary-file "magicsh-fd-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      ;; exec with no command persists fd3 redirection for builtins and
      ;; external children inside compounds.
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run
         default-config-env rt0 rctx
         (string-append
          "exec 3>fd3.txt
"
          "echo builtin >&3
"
          "/bin/sh -c \"echo external >&3\"
"
          "cat fd3.txt
")))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "builtin\nexternal\n")

      ;; exec redirecting stdout persists across following commands.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run
         default-config-env rt0 rctx
         "exec >stdout.txt; echo one; echo two\n"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "")
      (check-equal? (file->string (build-path tmp "stdout.txt")) "one\ntwo\n")

      ;; exec 2>&1 duplicates the current base stdout for later commands.
      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "exec 2>&1; echo err 1>&2"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "err\n")

      ;; Compound redirection to fd 3 is visible to nested external command.
      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run
         default-config-env rt0 rctx
         "{ /bin/sh -c \"echo nested >&3\"; } 3>nested.txt; cat nested.txt"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "nested\n"))
    (λ () (delete-directory/files tmp))))

(test-case "exec with command passes redirection fd table to host replacement"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define called (box #f))
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define host
    (make-host
     (λ (_argv _env _cwd _io) 127)
     #f
     (λ (argv env cwd fds)
       (set-box! called (list argv env cwd fds))
       (raise 'exec-replaced))))
  (define caught
    (with-handlers ([(λ (e) (eq? e 'exec-replaced)) (λ (_e) #t)])
      (run-source cfg0 rt0 rctx "exec mycmd >out.txt"
                  #:io io #:host host)
      #f))
  (check-true caught)
  (define call (unbox called))
  (check-equal? (car call) '("mycmd"))
  (define fds (cadddr call))
  (define fd1 (hash-ref fds 1 #f))
  (check-true (and fd1 (fd-entry? fd1))))

(test-case "runtime shell options: set -e/-u/-f/-C and pipefail"
  (define tmp (path->string (make-temporary-file "magicsh-opts-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file (build-path tmp "a.txt") (λ () (display "a")))
      (with-output-to-file (build-path tmp "existing") (λ () (display "old")))
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx "set -e; false; echo no"))
      (check-equal? st1 1)
      (check-equal? out1 "")
      (check-equal? err1 "")

      (for ([src (in-list '("set -e; false || true; echo ok"
                            "set -e; false && true; echo ok"
                            "set -e; if false; then echo no; fi; echo ok"
                            "set -e; ! true; echo ok"
                            "set -e; set +e; false; echo ok"))])
        (define-values (_c _r st _f out err)
          (capture-run default-config-env rt0 rctx src))
        (check-equal? st 0 src)
        (check-equal? err "" src)
        (check-equal? out "ok\n" src))

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx "set -eu; echo $-"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-true (string-contains? (string-trim out2) "e"))
      (check-true (string-contains? (string-trim out2) "u"))

      (define-values (_c3 _r3 st3 _f3 _out3 err3)
        (capture-run default-config-env rt0 rctx "set -u; echo $missing; echo no"))
      (check-equal? st3 2)
      (check-true (string-contains? err3 "parameter not set"))

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx "set -u; echo ${missing:-default}"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "default\n")

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx "set -f; echo *.txt"))
      (check-equal? st5 0)
      (check-equal? err5 "")
      (check-equal? out5 "*.txt\n")

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "set -o pipefail; /bin/sh -c 'exit 3' | cat; echo $?"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-equal? out6 "3\n")

      (define-values (_c7 _r7 st7 _f7 out7 err7)
        (capture-run default-config-env rt0 rctx
                     "set -e -o pipefail; /bin/sh -c 'exit 3' | cat; echo no"))
      (check-equal? st7 3)
      (check-equal? out7 "")
      (check-equal? err7 "")

      (define-values (_c8 _r8 st8 _f8 _out8 err8)
        (capture-run default-config-env rt0 rctx
                     "set -C; echo blocked > existing; echo after"))
      (check-equal? st8 1)
      (check-true (string-contains? err8 "cannot overwrite existing file"))
      (check-equal? (file->string (build-path tmp "existing")) "old")

      (define-values (_c9 _r9 st9 _f9 out9 err9)
        (capture-run default-config-env rt0 rctx
                     "set -C; echo new >| existing; cat existing"))
      (check-equal? st9 0)
      (check-equal? err9 "")
      (check-equal? out9 "new\n")

      (define-values (_c10 _r10 st10 _f10 out10 err10)
        (capture-run default-config-env rt0 rctx
                     "set -n; echo skipped; /bin/sh -c 'echo skipped'"))
      (check-equal? st10 0)
      (check-equal? err10 "")
      (check-equal? out10 ""))
    (λ () (delete-directory/files tmp))))

(test-case "set -a marks assignments for export across assignment paths"
  (define tmp (path->string (make-temporary-file "magicsh-allexport-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "set -a; FOO=bar; /bin/sh -c 'echo $FOO'"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "bar\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "set -a; for x in one; do :; done; /bin/sh -c 'echo $x'"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "one\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "set -a; echo ${z:=3}; /bin/sh -c 'echo $z'"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "3\n3\n")

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     "set -a; ((n=4)); /bin/sh -c 'echo $n'"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "4\n")

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "set -a; read v; /bin/sh -c 'echo $v'"
                     #:input "hello\n"))
      (check-equal? st5 0)
      (check-equal? err5 "")
      (check-equal? out5 "hello\n")

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "set -a; x=1; set +a; y=2; /bin/sh -c 'echo $x:$y'"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-equal? out6 "1:\n"))
    (λ () (delete-directory/files tmp))))

(test-case "type identifies keywords, aliases, builtins, functions, and files"
  (define tmp (path->string (make-temporary-file "magicsh-type-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx "type if echo"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "if is a shell keyword\necho is a shell builtin\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "alias ll='echo hi'; type ll; f() { :; }; type f"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2
                    "ll is an alias for echo hi\nf is a shell function\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "type ls"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-true (string-prefix? out3 "ls is /"))

      (define-values (_c4 _r4 st4 _f4 _out4 err4)
        (capture-run default-config-env rt0 rctx "type no_such_magicsh_cmd"))
      (check-equal? st4 1)
      (check-true (string-contains? err4 "not found")))
    (λ () (delete-directory/files tmp))))

(test-case "set -x emits PS4-prefixed expanded command trace"
  (define tmp (path->string (make-temporary-file "magicsh-xtrace-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "set -x; echo hi; set +x; echo bye"))
      (check-equal? st1 0)
      (check-equal? out1 "hi\nbye\n")
      (check-equal? err1 "+ echo hi\n+ set +x\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "PS4='TRACE '; set -x; FOO=bar :"))
      (check-equal? st2 0)
      (check-equal? out2 "")
      (check-equal? err2 "TRACE FOO=bar :\n"))
    (λ () (delete-directory/files tmp))))

(test-case "special parameters $0, $$, $! and isolated pipeline fd table"
  (define tmp (path->string (make-temporary-file "magicsh-special-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "echo $0; echo $$ $(echo $$)"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (define lines (string-split out1 "\n" #:trim? #f))
      (check-equal? (car lines) "magicsh")
      (define pids (string-split (cadr lines) " "))
      (check-equal? (length pids) 2)
      (check-equal? (car pids) (cadr pids))
      (check-true (regexp-match? #px"^[0-9]+$" (car pids)))

      (define-values (_c2 _r2 st2 _f2 _out2 err2)
        (capture-run default-config-env rt0 rctx "set -u; echo $!"))
      (check-equal? st2 2)
      (check-true (string-contains? err2 "parameter not set"))

      (define-values (_c3 rt3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "sleep 0.05 & p=$!; wait; echo $p"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-true (exact-integer? (runtime-env-last-bg-pid rt3)))
      (define bg-lines (string-split out3 "\n" #:trim? #f))
      (check-equal? (length bg-lines) 3)
      (check-true (regexp-match? #px"^[0-9]+$" (cadr bg-lines)))
      (check-equal? (cadr bg-lines)
                    (number->string (runtime-env-last-bg-pid rt3)))

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     (string-append
                      "exec 3>parent.txt\n"
                      "{ exec 3>child.txt; } | cat\n"
                      "echo parent >&3\n"
                      "cat parent.txt\n")))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "parent\n")
      (check-equal? (file->string (build-path tmp "parent.txt")) "parent\n"))
    (λ () (delete-directory/files tmp))))

(test-case "special builtin assignment persistence and readonly semantics"
  (define tmp (path->string (make-temporary-file "magicsh-special2-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx "FOO=bar :; echo $FOO"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "bar\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx "FOO=bar echo $FOO; echo \"<$FOO>\""))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "\n<>\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "FOO=bar eval 'echo $FOO'; echo $FOO"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "bar\nbar\n")

      (define-values (cfg4 _r4 st4 _f4 _out4 err4)
        (capture-run default-config-env rt0 rctx
                     "readonly x=1; echo $x; x=2; echo after"))
      (check-equal? st4 2)
      (check-true (string-contains? err4 "is read only"))
      (check-true (config-env-readonly? cfg4 "x"))

      (define-values (cfg5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx "readonly y=hello; unset y"))
      (check-equal? st5 2)
      (check-equal? out5 "")
      (check-true (string-contains? err5 "is read only"))
      (check-equal? (config-env-var cfg5 "y") "hello")
      (check-equal? (config-env-var
                     (config-env-from-snapshot (config-env-snapshot cfg5)) "y")
                    "hello")
      (check-true (config-env-readonly?
                   (config-env-from-snapshot (config-env-snapshot cfg5)) "y"))

      ;; Interactive shell reports the special-builtin error and continues.
      (define rt-interactive
        (initial-runtime-env #:cwd tmp
                             #:env (hash "PATH" "/usr/bin:/bin:/usr/local/bin"
                                         "HOME" tmp)
                             #:interactive? #t))
      (define-values (_ci _ri sti _fi outi erri)
        (capture-run default-config-env rt-interactive rctx
                     "readonly z=1; unset z; echo after"))
      (check-equal? sti 0)
      (check-equal? outi "after\n")
      (check-true (string-contains? erri "is read only"))

      (void))
    (λ () (delete-directory/files tmp))))

(test-case "command/read/getopts builtins"
  (define tmp (path->string (make-temporary-file "magicsh-posixbi-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "read a b; read c; echo \"$a|$b|$c\""
                     #:input "  one  two three\nfour five\n"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "one|two three|four five\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "IFS=: read a b; echo \"$a|$b\""
                     #:input "x:y:z\n"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "x|y:z\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "read -r a; read b; echo \"$a|$b\""
                     #:input "a\\ b\nc\\\nd\n"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "a\\ b|cd\n")

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     (string-append
                      "set +o warn-overrides; set -- -a -b val foo; "
                      "while getopts ':ab:' opt; do echo \"$opt:$OPTARG:$OPTIND\"; done; "
                      "echo \"rest:$OPTIND:$1\"")))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "a::2\nb:val:4\nrest:4:-a\n")

      (define-values (_c5 _r5 st5 _f5 out5 _err5)
        (capture-run default-config-env rt0 rctx
                     "set -- -x; getopts ':ab:' opt; echo \"$?:$opt:$OPTARG\""))
      (check-equal? st5 0)
      (check-equal? out5 "0:?:x\n")

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "command -v echo; command -v nosuch; echo status:$?"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-equal? out6 "echo\nstatus:127\n")

      (define-values (_c7 _r7 st7 _f7 out7 err7)
        (capture-run default-config-env rt0 rctx
                     "true() { echo wrapped; }; true; command true; echo status:$?"))
      (check-equal? st7 0)
      (check-true (regexp-match?
                   #rx"warning: shell-function overrides defs true" err7))
      (check-equal? out7 "wrapped\nstatus:0\n"))
    (λ () (delete-directory/files tmp))))

(test-case "loop assignments warn by default; set +o warn-overrides is explicit"
  (define tmp (path->string (make-temporary-file "magicsh-warn-loop-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "for x in a b c; do echo $x; done"))
      (check-equal? st1 0)
      (check-equal? out1 "a\nb\nc\n")
      (check-true (regexp-match?
                   #rx"warning: assignment overrides vars \"x\": \"a\" -> \"b\""
                   err1))
      (check-true (regexp-match?
                   #rx"warning: assignment overrides vars \"x\": \"b\" -> \"c\""
                   err1))

      ;; Explicit shell-level override suppression is opt-in, not contextual.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     (string-append
                      "set +o warn-overrides; "
                      "for x in a b c; do echo $x; done; "
                      "export E=1; export E=2; "
                      "alias ll='ls'; alias ll='ls -l'")))
      (check-equal? st2 0)
      (check-equal? out2 "a\nb\nc\n")
      (check-equal? err2 ""))
    (λ () (delete-directory/files tmp))))

(test-case "umask/printf/times/hash/alias/trap builtins"
  (define tmp (path->string (make-temporary-file "magicsh-morebi-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "umask 027; umask; umask -S; umask u=rwx,g=rx,o=; umask"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "0027\nu=rwx,g=rx,o=\n0027\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "printf '%s:%04d:%x\\n' hi 7 255; printf '%b' 'a\\nb\\n'; printf '%05d' -42"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "hi:0007:ff\na\nb\n-0042")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "times"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? (length (string-split out3 "\n" #:trim? #f)) 3)
      (check-true (regexp-match? #px"^[0-9]+m[0-9]+\\.[0-9]{3}s " out3))

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     "hash ls; hash; hash -r; hash"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-true (string-contains? out4 "ls="))

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "alias hi='echo hello'; hi world; alias; unalias hi; alias hi; echo status:$?"))
      (check-equal? st5 0)
      (check-true (string-contains? out5 "hello world\n"))
      (check-true (string-contains? out5 "hi='echo hello'\n"))
      (check-true (string-contains? out5 "status:1\n"))
      (check-true (string-contains? err5 "alias: hi: not found"))

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "trap -- 'echo bye' EXIT; trap -p; echo hi; exit 3"))
      (check-equal? st6 3)
      (check-equal? err6 "")
      (check-true (string-contains? out6 "trap -- 'echo bye' EXIT\n"))
      (check-true (string-contains? out6 "hi\nbye\n")))
    (λ () (delete-directory/files tmp))))

(test-case "EXIT trap runs on natural completion and errexit"
  (define tmp (path->string (make-temporary-file "magicsh-exittrap-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo bye' EXIT; echo hi"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "hi\nbye\n")

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo status:$?' EXIT; false"))
      (check-equal? st2 1)
      (check-equal? err2 "")
      (check-equal? out2 "status:1\n")

      (define-values (_c3 _r3 st3 _f3 _out3 err3)
        (capture-run default-config-env rt0 rctx
                     "trap 'false' EXIT; true"))
      (check-equal? st3 0)
      (check-equal? err3 "")

      (define-values (_c4 _r4 st4 _f4 _out4 err4)
        (capture-run default-config-env rt0 rctx
                     "trap 'exit 7' EXIT; false"))
      (check-equal? st4 7)
      (check-equal? err4 "")

      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "set -e; trap 'echo cleanup' EXIT; false; echo no"))
      (check-equal? st5 1)
      (check-equal? err5 "")
      (check-equal? out5 "cleanup\n")

      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo once' EXIT; exit 3"))
      (check-equal? st6 3)
      (check-equal? err6 "")
      (check-equal? out6 "once\n")

      (define-values (cfg7 _r7 st7 _f7 out7 err7)
        (capture-run default-config-env rt0 rctx
                     "trap 'MARK=done' EXIT; true"))
      (check-equal? st7 0)
      (check-equal? err7 "")
      (check-equal? out7 "")
      (check-equal? (config-env-var cfg7 "MARK") "done"))
    (λ () (delete-directory/files tmp))))

(test-case "pipeline negation, subshell exit, and command-substitution status"
  (define tmp (path->string (make-temporary-file "magicsh-subsh-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      ;; POSIX `! pipeline` negates the whole pipeline status, not stage 0.
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "! false | true; echo a:$?; ! true | false; echo b:$?; ! { false; }; echo c:$?"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "a:1\nb:0\nc:0\n")

      ;; Assignment/no-command status is the last command substitution status.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "x=$(false); echo a:$?; $(false); echo b:$?"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "a:1\nb:1\n")

      ;; `exit` only terminates the subshell / command substitution frame.
      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "(echo in; exit 4; echo no); echo outer:$?"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "in\nouter:4\n")

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     "x=$(exit 5; echo no); echo after:$?:$x"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "after:5:\n")

      ;; Subshell resets inherited traps but runs locally defined EXIT traps.
      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo outer' EXIT; (trap 'echo sub' EXIT; echo in); echo after"))
      (check-equal? st5 0)
      (check-equal? err5 "")
      (check-equal? out5 "in\nsub\nafter\nouter\n")

      ;; exec inside a simulated subshell only terminates the subshell frame.
      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "(exec /bin/echo hi; echo no); echo outer:$?"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-equal? out6 "hi\nouter:0\n"))
    (λ () (delete-directory/files tmp))))

(test-case "POSIX kill/jobs options and set -m"
  (define tmp (path->string (make-temporary-file "magicsh-killopt-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "kill -l 9; kill -l 143; kill -s TERM 999999; echo rc=$?"))
      (check-equal? st1 0)
      (check-equal? out1 "KILL\nTERM\nrc=1\n")
      (check-true (string-contains? err1 "kill: failed for pid 999999"))

      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "set -m; echo flags:$-; set +m; echo flags2:$-"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "flags:m\nflags2:\n"))
    (λ () (delete-directory/files tmp))))
