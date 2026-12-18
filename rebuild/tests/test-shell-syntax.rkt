#lang racket

;;; Tests for the complete shell syntax layer: lexer/parser/AST, expansion,
;;; redirections, pipelines, control flow, functions, source/eval.

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/string
         "../magicsh/syntax/ast.rkt"
         "../magicsh/syntax/ast-io.rkt"
         "../magicsh/syntax/parser.rkt"
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/racket-context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/runner.rkt")

(define (capture-run cfg rt rctx source #:host [host default-host])
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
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
                        "echo $[echo hi"))])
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
                     "echo $[echo hi]-`echo bye`; echo $[echo $[echo deep]]"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "hi-bye\ndeep\n")

      (define-values (cfg2 _rt2 st2 _fx2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "X=old; echo $[X=new; echo $X]; echo $X"))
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
                     "for x in a b c; do echo $x; done"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "a\nb\nc\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "set -- p q; for x; do echo $x; done"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "p\nq\n")

      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run
         default-config-env rt0 rctx
         "for x in 1 2 3 4; do if test $x = 2; then continue; fi; if test $x = 4; then break; fi; echo $x; done"))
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
         "for x in foo bar baz; do case $x in f*) echo F;; bar|baz) echo B;; esac; done"))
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
                     "X=old; (X=new; cd /; echo $X; pwd); echo $X; pwd"))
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
