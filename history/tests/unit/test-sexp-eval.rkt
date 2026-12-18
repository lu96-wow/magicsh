#lang racket

;;; Unit tests for the isolated persistent s-expression REPL environment.

(require rackunit
         racket/string
         racket/runtime-path
         "../../magicsh/shell/sexp/namespace.rkt"
         "../../magicsh/shell/sexp/evaluator.rkt"
         "../../magicsh/shell/sexp/deps.rkt"
         "../../magicsh/shell/sexp/api.rkt"
         "../../magicsh/shell/exec/adapter.rkt"
         "../../magicsh/shell/jobs/table.rkt"
         "../../magicsh/shell/command.rkt"
         "../../magicsh/shell/registry.rkt"
         "../../magicsh/shell/control.rkt"
         "../../magicsh/shell/state.rkt"
         "../../magicsh/shell/env.rkt"
         "../../magicsh/global-state.rkt")

(define-runtime-path command-module-path "../../magicsh/shell/command.rkt")

(define (run ev src [status 0])
  (define out (open-output-string))
  (define err (open-output-string))
  (define r (with-handlers ([shell-exit? (λ (e) (cons 'exit (shell-exit-code e)))])
              (sexp-evaluator-eval! ev src
                                    #:out out
                                    #:err err
                                    #:status status)))
  (values r (get-output-string out) (get-output-string err)))

(test-case "s-exp evaluator is a persistent Racket namespace (define works)"
  (check-true (and (member 'racket/base default-sexp-env-dependencies) #t))
  (define ev0 (make-sexp-evaluator))
  (define-values (r0 out0 err0)
    (run ev0 "(define (add2 y) (+ y 2))\n(define-values (a b) (values 20 21))\n(add2 a)"))
  (check-equal? r0 0)
  (check-equal? out0 "22\n")
  (check-equal? err0 ""))

(test-case "s-exp evaluator is a persistent Racket namespace"
  (define ev (make-sexp-evaluator))
  (define-values (r out err) (run ev "(+ 1 2)"))
  (check-equal? r 0)
  (check-equal? out "3\n")
  (check-equal? err "")
  ;; definitions persist across submissions
  (define-values (r2 out2 err2) (run ev "(define x 41)"))
  (check-equal? out2 "")
  (define-values (r3 out3 err3) (run ev "(+ x 1)"))
  (check-equal? out3 "42\n")
  ;; void results are not printed
  (define-values (_r4 out4 _e4) (run ev "(void)"))
  (check-equal? out4 "")
  ;; separate evaluators have separate namespaces
  (define ev2 (make-sexp-evaluator))
  (define-values (r5 out5 err5) (run ev2 "x"))
  (check-equal? r5 1)
  (check-equal? out5 "")
  (check-true (string-contains? err5 "x")))

(test-case "s-exp evaluator prints output and reports errors"
  (define ev (make-sexp-evaluator))
  (define-values (r out err) (run ev "(displayln \"hello\")"))
  (check-equal? r 0)
  (check-equal? out "hello\n")
  (check-equal? err "")
  (define-values (r2 out2 err2) (run ev "(error \"boom\")"))
  (check-equal? r2 1)
  (check-equal? out2 "")
  (check-true (string-contains? err2 "boom"))
  ;; read error is reported, shell stays usable
  (define-values (r3 _out3 err3) (run ev "("))
  (check-equal? r3 1)
  (check-true (string-contains? err3 "read"))
  (define-values (r4 out4 _err4) (run ev "(+ 2 3)"))
  (check-equal? r4 0)
  (check-equal? out4 "5\n"))

(test-case "s-exp evaluator maps sh-status and exposes shell/sexp API"
  (define ev (make-sexp-evaluator))
  (define-values (r out _err) (run ev "(sh-status 'failed 7)"))
  (check-equal? r 7)
  ;; sh-status updates $? without noisy REPL printing
  (check-equal? out "")
  (define-values (r2 out2 _err2) (run ev "(sh-status 'ok 0)" 7))
  (check-equal? r2 0)
  (check-equal? out2 "")
  (define-values (r3 out3 err3)
    (run ev "(sh-run/string (sh-cmd \"echo\" \"captured\"))"))
  (check-equal? r3 0)
  (check-equal? out3 "\"captured\\n\"\n")
  (check-equal? err3 ""))

(test-case "dynamic command registry replacement is shared by shell and s-exp"
  (define ev (make-sexp-evaluator))
  (define registry (sexp-evaluator-registry ev))
  (define-values (r1 out1 err1)
    (run ev
         (string-append
          "(register-command!"
          " (command-lambda \"echo\""
          "   (λ (args in out) (out \"CUSTOM\\n\") 0)))")))
  (check-equal? r1 0)
  (check-equal? out1 "")
  (check-equal? err1 "")
  ;; name resolution in s-exp mode sees the replacement
  (define-values (r2 out2 err2)
    (run ev "(sh-run/string (sh-cmd \"echo\" \"x\"))"))
  (check-equal? r2 0)
  (check-equal? out2 "\"CUSTOM\\n\"\n")
  (check-equal? err2 "")
  ;; shell mode with the same session registry sees it too
  (define shell-out (open-output-string))
  (define shell-err (open-output-string))
  (define status
    (parameterize ([current-shell-commands registry]
                   [current-output-port shell-out]
                   [current-error-port shell-err])
      (shell-execute-source! "echo shell" 0)))
  (check-equal? status 0)
  (check-equal? (get-output-string shell-out) "CUSTOM\n")
  (check-equal? (get-output-string shell-err) "")
  ;; unregister removes it from the live registry
  (define-values (r3 out3 err3)
    (run ev "(begin (unregister-command! \"echo\") (lookup-command \"echo\"))"))
  (check-equal? r3 0)
  (check-equal? out3 "#f\n")
  (check-equal? err3 ""))

(test-case "s-exp environment exposes explicit computations and sh-bind"
  (define ev (make-sexp-evaluator))
  (define-values (r out err)
    (run ev
         (string-append
          "(sh-run/string"
          " (sh-bind (sh-cmd \"test\" \"1\" \"=\" \"1\")"
          "   (λ (st) (if (zero? st) (sh-cmd \"echo\" \"ok\")"
          "                     (sh-cmd \"echo\" \"bad\")))))")))
  (check-equal? r 0)
  (check-equal? out "\"ok\\n\"\n")
  (check-equal? err ""))

(test-case "exit in s-exp environment raises shell-exit"
  (define ev (make-sexp-evaluator))
  (define-values (r _out _err) (run ev "(exit 5)"))
  (check-equal? r '(exit . 5)))

(test-case "environment dependencies are configurable"
  ;; customizable via parameter
  (define ev (parameterize ([current-sexp-env-dependencies
                             (list 'racket/base 'magicsh/shell/sexp/api)])
               (make-sexp-evaluator)))
  (check-equal? (sexp-evaluator-dependencies ev)
                '(racket/base magicsh/shell/sexp/api))
  (define-values (r out err) (run ev "(define x 40) (+ x 2)"))
  (check-equal? r 0)
  (check-equal? out "42\n")
  (check-equal? err "")
  ;; racket/string is not loaded by default in this custom list
  (define-values (r2 _out2 err2) (run ev "(string-join '(\"a\" \"b\") \"-\")"))
  (check-equal? r2 1)
  (check-true (string-contains? err2 "string-join"))
  ;; customizable via keyword argument
  (define ev2 (make-sexp-evaluator
               #:requires '(racket/base racket/string magicsh/shell/sexp/api)))
  (define-values (r3 out3 err3)
    (run ev2 "(string-join '(\"a\" \"b\") \"-\")"))
  (check-equal? r3 0)
  (check-equal? out3 "\"a-b\"\n")
  (check-equal? err3 "")
  (define-values (r4 out4 _err4)
    (run ev2 "(define (f y) (* y 2)) (f 21)"))
  (check-equal? r4 0)
  (check-equal? out4 "42\n")
  ;; shell/sexp API follows the configured dependency list
  (define-values (r5 out5 _err5) (run ev2 "(procedure? sh-run)"))
  (check-equal? r5 0)
  (check-equal? out5 "#t\n")
  (define ev3 (make-sexp-evaluator #:requires '(racket/base)))
  (define-values (r6 out6 _err6) (run ev3 "(procedure? sh-run)"))
  (check-equal? r6 1)
  (check-equal? out6 ""))

(test-case "evaluator shares shell API runtime with host"
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define ev (make-sexp-evaluator))
    (define-values (r _out err)
      (run ev "(sh-start (sh-cmd \"sleep\" \"5\"))"))
    (check-equal? r 0)
    (check-equal? err "")
    (define jobs (sh-jobs))
    (check-equal? (length jobs) 1)
    (sh-kill (car jobs) 'KILL)
    (let loop ([i 0])
      (when (and (< i 50) (eq? (job-state (car (sh-jobs))) 'running))
        (sleep 0.01)
        (loop (add1 i))))
    (check-true (or (null? (sh-jobs))
                    (sh-killed? (sh-job-status (car (sh-jobs))))))))

(test-case "builtins are callable command lambdas and composable"
  (define ev (make-sexp-evaluator))
  (define cmds (sexp-evaluator-commands ev))
  (check-true (and (command-table-ref cmds "pwd") #t))
  (check-true (and (command-table-ref cmds "echo") #t))
  (check-true (and (command-table-ref cmds "ls") #t))
  (define-values (r out err) (run ev "(sh-run (pwd))"))
  (check-equal? r 0)
  (check-equal? out (string-append (regexp-replace #rx"/$" (path->string (current-directory)) "") "\n"))
  (check-equal? err "")
  (define-values (r2 out2 e2) (run ev "(sh-run (echo \"hi\"))"))
  (check-equal? r2 0)
  (check-equal? out2 "hi\n")
  (check-equal? e2 "")
  (define-values (r3 out3 _e3)
    (run ev "(sh-run/string (sh-pipe (echo \"hello\") (sh-cmd \"tr\" \"a-z\" \"A-Z\")))"))
  (check-equal? r3 0)
  (check-equal? out3 "\"HELLO\\n\"\n")
  (define-values (r3b out3b _e3b)
    (run ev "(sh-run/string (sh-cmd echo \"via-cmd\"))"))
  (check-equal? r3b 0)
  (check-equal? out3b "\"via-cmd\\n\"\n")
  (define-values (r4 out4 _e4)
    (run ev "(sh-run/string (ls \"-d\" \"/tmp\"))"))
  (check-equal? r4 0)
  (check-equal? out4 "\"/tmp\\n\"\n"))

(test-case "command lambda state changes persist across s-exp and shell"
  (define tmp (path->string (make-temporary-directory "magicsh-sexp-state-~a")))
  (define old (current-directory))
  (dynamic-wind
    void
    (λ ()
      (define ev (make-sexp-evaluator))
      (define src (format "(sh-run (cd ~s))\n(sh-run (pwd))" tmp))
      (define-values (r out err) (run ev src))
      (check-equal? r 0)
      (check-equal? out (string-append tmp "\n"))
      (check-equal? err "")
      (parameterize ([current-output-port (open-output-string)]
                     [current-error-port (open-output-string)]
                     [current-shell-commands (sexp-evaluator-commands ev)])
        (define status (shell-execute-source! "pwd" 0))
        (check-equal? status 0)))
    (λ ()
      (current-directory old)
      (with-handlers ([exn? void]) (delete-directory/files tmp)))))

(test-case "work-path is a built-in s-exp variable synced with global state"
  (refresh-global-state-from-process!)
  (define old-cwd (current-directory))
  (define old-wp (work-path))
  (define tmp (path->string (make-temporary-directory "magicsh-workpath-~a")))
  (dynamic-wind
    void
    (λ ()
      (define ev (make-sexp-evaluator))
      (define-values (r0 out0 err0) (run ev "work-path"))
      (check-equal? r0 0)
      (check-equal? out0 (format "~s\n" (work-path)))
      (check-equal? err0 "")
      ;; shell `cd` updates global state; next form sees refreshed variable
      (define-values (r1 out1 _err1)
        (run ev (format "(sh-run (cd ~s))\nwork-path" tmp)))
      (check-equal? r1 0)
      (check-equal? out1 (format "~s\n" tmp))
      (check-equal? (work-path) tmp)
      ;; assigning work-path updates global state and process cwd
      (define-values (r2 out2 _err2) (run ev "(set! work-path \"/\")"))
      (check-equal? r2 0)
      (check-equal? out2 "")
      (check-equal? (work-path) "/")
      (check-equal? (path->string (current-directory)) "/"))
    (λ ()
      (set-work-path! old-wp)
      (current-directory old-cwd)
      (with-handlers ([exn? void]) (delete-directory/files tmp)))))

(test-case "command values are lazy and require explicit sh-run"
  (define ev (make-sexp-evaluator))
  ;; bare command invocation is not executed; hint on stderr
  (define-values (r out err) (run ev "(echo \"hi\")"))
  (check-equal? r 0)
  (check-equal? out "")
  (check-true (string-contains? err "sh-run"))
  ;; if selecting a command still requires sh-run
  (define-values (r2 out2 err2)
    (run ev "(if 0 (echo \"yes\") (echo \"no\"))"))
  (check-equal? r2 0)
  (check-equal? out2 "")
  (check-true (string-contains? err2 "sh-run"))
  ;; wrapping the selected branch with sh-run executes it
  (define-values (r3 out3 err3)
    (run ev "(sh-run (if 0 (echo \"yes\") (echo \"no\")))"))
  (check-equal? r3 0)
  (check-equal? out3 "yes\n")
  (check-equal? err3 "")
  (define-values (r4 out4 err4)
    (run ev "(sh-run (if #f (echo \"yes\") (echo \"no\")))"))
  (check-equal? r4 0)
  (check-equal? out4 "no\n")
  (check-equal? err4 "")
  ;; non-tail command values are inert and produce no side effects
  (define-values (r5 out5 err5)
    (run ev "(begin (echo \"a\") 42)"))
  (check-equal? r5 0)
  (check-equal? out5 "42\n")
  (check-equal? err5 ""))

(test-case "custom dependency module contributes command lambdas to both modes"
  (define modfile (path->string (make-temporary-file "magicsh-cmdmod-~a")))
  (define outfile (path->string (make-temporary-file "magicsh-cmdout-~a")))
  (define emitted (make-temporary-file "magicsh-emitted-~a"))
  (delete-file emitted)
  (call-with-output-file modfile
    #:exists 'truncate/replace
    (λ (out)
      (fprintf out "#lang racket\n")
      (fprintf out "(require (file ~s))\n" (path->string command-module-path))
      (fprintf out "(provide myecho)\n")
      (fprintf out "(define myecho (make-external-command \"myecho\" \"echo\"))\n")))
  (dynamic-wind
    void
    (λ ()
      (define ev (make-sexp-evaluator
                  #:requires (list 'racket/base 'magicsh/shell/sexp/api modfile)))
      (check-true (and (command-table-ref (sexp-evaluator-commands ev) "myecho") #t))
      ;; s-exp direct invocation + composition
      (define-values (r out err)
        (run ev "(sh-run/string (myecho \"from-sexp\"))"))
      (check-equal? r 0)
      (check-equal? out "\"from-sexp\\n\"\n")
      (check-equal? err "")
      ;; shell syntax resolves the same command env from dependency modules
      (parameterize ([current-output-port (open-output-string)]
                     [current-error-port (open-output-string)]
                     [current-shell-commands (sexp-evaluator-commands ev)])
        (define status
          (shell-execute-source!
           (format "myecho from-shell > ~a" outfile)
           0))
        (check-equal? status 0))
      (check-equal? (file->string outfile) "from-shell\n"))
    (λ ()
      (for ([p (list modfile outfile emitted)])
        (with-handlers ([exn? void]) (delete-file p))))))

