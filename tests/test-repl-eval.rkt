#lang racket

;;; Unit tests for the s-expression evaluator and its config/runtime boundary.

(require rackunit
         racket/port
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/runner.rkt"
         "../magicsh/exec/effect.rkt"
         "../magicsh/exec/computation.rkt"
         "../magicsh/exec/api.rkt"
         "../magicsh/repl/evaluator.rkt"
         "../magicsh/repl/value.rkt"
         "../magicsh/session.rkt")

(define (capture-eval cfg rt rctx source)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (cfg* rt* status eval-values effects)
    (eval-repl-source cfg rt rctx source
                      #:io io
                      #:host (make-host (λ (_argv _env _cwd _io) 0))))
  (values cfg* rt* status eval-values effects
          (get-output-string out)
          (get-output-string err)))

(test-case "repl supports top-level define-syntax transformers"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define-syntax wow (lambda (stx) #'\"wow\"))\n"
      "(wow)")))
  (check-equal? status 0)
  (check-equal? out "")
  (check-equal? err "")
  (check-equal? (last values) "wow"))

(test-case "define-sh in repl writes defs only; call is lazy"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))

  (define-values (cfg1 rt1 status1 values1 _fx1 out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(define-sh (greet who) (sh-cmd \"echo\" who))"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? out1 "")
  (check-true (config-env-has-def? cfg1 'greet))
  (check-false (config-env-has-binding? cfg1 "greet-who"))
  (check-true (eq? rt1 rt0))
  (check-equal? (length values1) 1)
  (check-true (sh-def-value? (car values1)))
  (check-equal? (sh-def-value-name (car values1)) 'greet)
  (check-true (command-spec? (sh-def-value-spec (car values1))))

  ;; repl call returns a lazy computation, does not execute
  (define-values (cfg2 rt2 status2 values2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(greet \"world\")"))
  (check-equal? status2 0)
  (check-equal? out2 "")
  (check-equal? err2 "")
  (check-true (= (length values2) 1))
  (check-true (sh-comp? (car values2)))
  (check-true (eq? cfg2 cfg1))
  (check-true (eq? rt2 rt0))
  ;; explicit run proves the computation was built from the current config
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (_c _r st _fx)
    (run-source cfg2 rt2 rctx (car values2) #:io io))
  (check-equal? st 0)
  (check-equal? (get-output-string out) "world\n"))

(test-case "define-sh returns a definition value usable directly by bind-shell-command"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))

  ;; Capture the returned value in a Racket variable, call it, and pass the
  ;; value (not a quoted symbol) to bind-shell-command.
  (define-values (cfg1 _rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define say (define-sh (say who) (sh-cmd \"echo\" who)))\n"
      "(bind-shell-command \"say-shell\" say)\n"
      "say")))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-true (sh-def-value? (last values1)))
  (check-true (config-env-has-binding? cfg1 "say-shell"))

  ;; The handle itself is callable and returns a lazy sh-comp.
  (define-values (_c2 _r2 st2 vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(sh-run (say \"repl\"))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "repl\n")
  (check-equal? vals2 (list 0))

  ;; Shell binding uses the same definition.
  (define out3 (open-output-string))
  (define err3 (open-output-string))
  (define-values (_c3 _r3 st3 _fx3)
    (run-source cfg1 rt0 rctx "say-shell world"
                #:io (io-ports (open-input-string "") out3 err3)
                #:host (make-host (λ (_argv _env _cwd _io) 0))))
  (check-equal? st3 0)
  (check-equal? (get-output-string err3) "")
  (check-equal? (get-output-string out3) "world\n")

  ;; define-sh also works nested directly in bind-shell-command.
  (define-values (cfg4 _rt4 st4 _vals4 _fx4 _out4 err4)
    (capture-eval
     cfg1 rt0 rctx
     "(bind-shell-command \"nested\" (define-sh (nested x) (sh-cmd \"echo\" x)))"))
  (check-equal? st4 0)
  (check-equal? err4 "")
  (check-true (config-env-has-binding? cfg4 "nested"))
  (check-true (config-env-has-def? cfg4 'nested))

  ;; Definition symbols, command-refs, and command-specs are accepted targets.
  (define-values (cfg5 _rt5 st5 _vals5 _fx5 _out5 err5)
    (capture-eval
     cfg4 rt0 rctx
     "(bind-shell-command \"nested-by-symbol\" 'nested)\n(bind-shell-command \"ls-fixed\" (make-external-spec \"ls\"))\n(bind-shell-command \"greet-ref\" (def-ref 'greet))"))
  (check-equal? st5 0)
  (check-equal? err5 "")
  (check-true (config-env-has-binding? cfg5 "nested-by-symbol"))
  (check-equal? (command-ref-kind (config-env-binding cfg5 "nested-by-symbol")) 'def)
  (check-equal? (command-ref-target (config-env-binding cfg5 "nested-by-symbol")) 'nested)
  (check-true (config-env-has-binding? cfg5 "ls-fixed"))
  (check-equal? (command-ref-kind (config-env-binding cfg5 "ls-fixed")) 'spec)
  (check-true (config-env-has-binding? cfg5 "greet-ref"))

  ;; Invalid targets still fail clearly.
  (define-values (_c6 _r6 st6 _vals6 _fx6 _out6 err6)
    (capture-eval cfg5 rt0 rctx "(bind-shell-command \"bad\" 42)"))
  (check-equal? st6 1)
  (check-true (regexp-match? #rx"sh-def-value" err6)))

(test-case "bind-shell-command macro uses ordinary identifier syntax with string compatibility"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define-sh (say who) (sh-cmd \"echo\" who))\n"
      "(bind-shell-command say-shell say)\n"
      "(bind-shell-command fresh-name say)\n"
      "(bind-shell-command (string-append \"dy\" \"n\") say)\n"
      "(bind-shell-command \"old-style\" 'say)")))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (for ([name '("say-shell" "fresh-name" "dyn" "old-style")])
    (check-true (config-env-has-binding? cfg1 name))
    (define ref (config-env-binding cfg1 name))
    (check-equal? (command-ref-kind ref) 'def)
    (check-equal? (command-ref-target ref) 'say))

  ;; unbind-shell-command uses the same identifier-to-string surface syntax.
  (define-values (cfg2 _rt2 status2 _values2 _fx2 _out2 err2)
    (capture-eval cfg1 rt0 rctx "(unbind-shell-command say-shell)"))
  (check-equal? status2 0)
  (check-equal? err2 "")
  (check-false (config-env-has-binding? cfg2 "say-shell"))
  (check-true (config-env-has-def? cfg2 'say)))

(test-case "define-sh reports header and body type errors with actionable hints"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))

  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx "(define-sh \"ls\" \"ls --color\")"))
  (check-equal? status1 1)
  (check-true (regexp-match? #rx"Racket symbol" err1))
  (check-true (config-env=? cfg0 cfg1))

  (define-values (cfg2 _rt2 status2 _values2 _fx2 _out2 err2)
    (capture-eval cfg1 rt0 rctx "(define-sh (bad-string) \"ls --color\")"))
  (check-equal? status2 1)
  (check-true (regexp-match? #rx"sh-comp" err2))
  (check-true (regexp-match? #rx"sh-parse" err2))
  (check-true (regexp-match? #rx"define-sh-lambda" err2))
  (check-true (config-env=? cfg1 cfg2))
  (check-false (config-env-has-def? cfg2 'bad-string))

  (define-values (cfg3 _rt3 status3 _values3 _fx3 _out3 err3)
    (capture-eval cfg2 rt0 rctx "(define-sh (bad) 42)"))
  (check-equal? status3 1)
  (check-true (regexp-match? #rx"sh-comp" err3))
  (check-true (regexp-match? #rx"number literal" err3))
  (check-true (config-env=? cfg2 cfg3))

  ;; Non-literal expressions are checked when the command is invoked.
  (define-values (cfg4 _rt4 status4 _values4 _fx4 _out4 err4)
    (capture-eval
     cfg3 rt0 rctx
     (string-append
      "(define-sh (bad) (if #t \"oops\" (sh-cmd \"echo\" \"ok\")))\n"
      "(bad)")))
  (check-equal? status4 1)
  (check-true (regexp-match? #rx"sh-comp" err4))
  (check-true (config-env-has-def? cfg4 'bad)))

(test-case "redefining definitions and shell bindings warns but still overrides"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define-sh (first) (sh-cmd \"echo\" \"one\"))\n"
      "(define-sh (first) (sh-cmd \"echo\" \"two\"))\n"
      "(define-sh (second) (sh-cmd \"echo\" \"other\"))\n"
      "(bind-shell-command sample first)\n"
      "(bind-shell-command sample second)")))
  (check-equal? status1 0)
  (check-true (regexp-match?
               #rx"warning: define-sh overrides defs first" err1))
  (check-true (regexp-match?
               #rx"warning: bind-shell-command overrides bindings \"sample\""
               err1))
  (check-equal? (command-ref-target (config-env-binding cfg1 "sample"))
                'second)
  ;; The later definition is installed.
  (define-values (_c2 _r2 st2 _vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(sh-run (first))"))
  (check-equal? st2 0)
  (check-equal? out2 "two\n")
  (check-equal? err2 ""))

(test-case "env setters, env-use, and load-env warn on duplicate overrides"
  (define snap2 (path->string (make-temporary-file "magicsh-warn-env2-~a")))
  (define snap3 (path->string (make-temporary-file "magicsh-warn-env3-~a")))
  (dynamic-wind
    void
    (λ ()
      (define cfg0 default-config-env)
      (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
      (define rctx (make-racket-context))
      (define-values (cfg1 _rt1 status1 _values1 _fx1 out1 err1)
        (capture-eval
         cfg0 rt0 rctx
         (string-append
          "(define e1 (env-set-var (env-empty) \"A\" \"1\"))\n"
          "(define e2 (env-set-var e1 \"A\" \"2\"))\n"
          "(env-use e2)\n"
          "(save-env e2 " (format "~s" snap2) ")\n"
          "(define e3 (env-set-var e2 \"A\" \"3\"))\n"
          "(save-env e3 " (format "~s" snap3) ")\n"
          "(load-env " (format "~s" snap3) ")\n"
          "(env-use e3)")))
      (check-equal? status1 0)
      (check-equal? out1 "")
      (check-true (regexp-match?
                   #rx"warning: env-set-var overrides vars \"A\": \"1\" -> \"2\""
                   err1))
      (check-true (regexp-match?
                   #rx"warning: env-set-var overrides vars \"A\": \"2\" -> \"3\""
                   err1))
      (check-true (regexp-match?
                   #rx"warning: load-env overrides vars \"A\": \"2\" -> \"3\""
                   err1))
      (check-true (regexp-match?
                   #rx"warning: env-use overrides vars \"A\": \"2\" -> \"3\""
                   err1))
      (check-equal? (config-env-var cfg1 "A") "3"))
    (λ ()
      (with-handlers ([exn? void]) (delete-file snap2))
      (with-handlers ([exn? void]) (delete-file snap3)))))

(test-case "shell export, alias, and function overrides warn on duplicate names"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg1 _rt1 status1 _values1 _fx1 out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(sh-run \"export WX=1; export WX=2\")\n"
      "(sh-run \"alias ll='ls'; alias ll='ls -l'\")\n"
      "(sh-run \"foo() { echo a; }; foo() { echo b; }\")")))
  (check-equal? status1 0)
  (check-equal? out1 "")
  (check-true (regexp-match?
               #rx"warning: export overrides vars \"WX\": \"1\" -> \"2\""
               err1))
  (check-true (regexp-match?
               #rx"warning: alias overrides aliases \"ll\""
               err1))
  (check-true (regexp-match?
               #rx"warning: shell-function overrides defs foo"
               err1)))

(test-case "explicit override APIs suppress duplicate warnings"
  (define snap (path->string (make-temporary-file "magicsh-override-env-~a")))
  (dynamic-wind
    void
    (λ ()
      (define cfg0 default-config-env)
      (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
      (define rctx (make-racket-context))
      (define-values (cfg1 _rt1 status1 _values1 _fx1 out1 err1)
        (capture-eval
         cfg0 rt0 rctx
         (string-append
          "(env-use (env-set-var (env-empty) \"A\" \"1\"))\n"
          "(with-explicit-override (env-use (env-set-var (current-env) \"A\" \"2\")))\n"
          "(save-env (env-set-var (current-env) \"A\" \"3\" #:override? #t) "
          (format "~s" snap) ")\n"
          "(load-env " (format "~s" snap) " #:override? #t)\n"
          "(env-set-var (env-set-var (env-empty) \"V\" \"1\") \"V\" \"2\")\n"
          "(env-set-var (env-set-var (env-empty) \"W\" \"1\") \"W\" \"2\" "
          "#:override? #t)\n"
          "(env-add (env-set-var (env-empty) \"Z\" \"1\") "
          "(env-set-var (env-empty) \"Z\" \"2\") #:override? #t)\n"
          "(define-sh (first) (sh-cmd \"echo\" \"one\"))\n"
          "(define-sh (first) #:override? #t (sh-cmd \"echo\" \"two\"))\n"
          "(define-sh/override (first) (sh-cmd \"echo\" \"three\"))\n"
          "(define-sh (second) (sh-cmd \"echo\" \"other\"))\n"
          "(bind-shell-command sample first)\n"
          "(bind-shell-command sample second #:override? #t)\n"
          "(bind-shell-command/override sample first)")))
      (check-equal? status1 0)
      ;; Only the first explicit env-set-var V 1->2 (without #:override?) warns.
      (check-true (regexp-match?
                   #rx"warning: env-set-var overrides vars \"V\""
                   err1))
      (check-false (regexp-match? #rx"warning: define-sh" err1))
      (check-false (regexp-match? #rx"warning: bind-shell-command" err1))
      (check-false (regexp-match? #rx"warning: env-use" err1))
      (check-false (regexp-match? #rx"warning: load-env" err1))
      (check-false (regexp-match? #rx"warning: env-set-var overrides vars \"W\"" err1))
      (check-false (regexp-match? #rx"warning: env-add" err1))
      (check-equal? out1 "")
      (check-equal? (command-ref-target (config-env-binding cfg1 "sample"))
                    'first))
    (λ () (with-handlers ([exn? void]) (delete-file snap)))))

(test-case "bind-shell-command in repl + sh-run through hook"
  (define cfg0
    (config-env-define-sh default-config-env '(greet who)
                          '(sh-cmd "echo" who)))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))

  (define-values (cfg1 rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(define-sh (greet who) (sh-cmd \"echo\" who))\n(bind-shell-command \"greet-who\" greet)"))
  (check-equal? status1 0)
  (check-true (regexp-match?
               #rx"warning: define-sh overrides defs greet" err1))
  (check-true (config-env-has-binding? cfg1 "greet-who"))
  (check-equal? (config-env-def-keys cfg1) (config-env-def-keys cfg0))
  (check-true (eq? rt1 rt0))
  (check-equal? (length values1) 2)
  (check-true (sh-def-value? (car values1)))

  (define-values (cfg2 rt2 status2 values2 _fx2 out2 err2)
    (capture-eval cfg1 rt1 rctx
                  "(sh-run (sh-cmd \"greet-who\" \"world\"))"))
  (check-equal? status2 0)
  (check-equal? err2 "")
  (check-equal? out2 "world\n")
  (check-equal? values2 (list 0))
  (check-true (eq? cfg2 cfg1))
  (check-true (eq? rt2 rt1))

  (define-values (cfg3 rt3 status3 _values3 _fx3 _out3 _err3)
    (capture-eval cfg2 rt2 rctx
                  "(unbind-shell-command \"greet-who\")"))
  (check-equal? status3 0)
  (check-false (config-env-has-binding? cfg3 "greet-who"))
  (check-true (config-env-has-def? cfg3 'greet))
  (check-true (eq? rt3 rt2)))

(test-case "sh-run updates config-env through evaluator state"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(sh-run (sh-cmd \"export\" \"FOO=bar\"))"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? values1 (list 0))
  (check-equal? (config-env-var cfg1 "FOO") "bar")
  (check-true (config-env-exported? cfg1 "FOO"))
  (check-true (eq? rt1 rt0))
  (define diff (config-env-diff cfg0 cfg1))
  (check-equal? (config-diff-added-vars diff) '("FOO"))
  (check-equal? (config-diff-exports-changed diff) '("FOO")))

(test-case "ordinary Racket define/require only changes racket-context"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     "(define (twice x) (* 2 x))\n(require racket/string)\n(list (twice 21) (string-join (list \"a\" \"b\") \"-\"))"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? values1 (list (void) (void) (list 42 "a-b")))
  (check-true (config-env=? cfg0 cfg1))
  (check-equal? (config-env-digest cfg0) (config-env-digest cfg1))
  (check-equal? rt1 rt0)
  ;; config snapshot is not dirtied by Racket-side definitions
  (check-true (config-diff-empty? (config-env-diff cfg0 cfg1)))
  ;; top-level require is recorded in racket-context.requires
  (check-not-false (member 'racket/string (racket-context-requires rctx))))

(test-case "top-level require records module dependencies and dedupes"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define gen0 (racket-context-generation rctx))
  (define-values (cfg1 rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(require racket/string)\n"
      "(require (only-in racket/list first second))\n"
      "(require (prefix-in s: racket/string))\n"
      "(list (string-join (list \"a\" \"b\") \"-\") (first (list 1 2)))")))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? (last values1) (list "a-b" 1))
  (check-equal? (racket-context-requires rctx)
                '(racket/string racket/list))
  (check-true (> (racket-context-generation rctx) gen0))
  ;; requires only affect racket-context, never config/runtime snapshots.
  (check-true (config-env=? cfg0 cfg1))
  (check-true (eq? rt1 rt0)))

(test-case "define-sh lambda sugar and sh-run/string capture"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(define-sh hello (lambda (who) (sh-cmd \"echo\" who)))"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-true (config-env-has-def? cfg1 'hello))
  (check-false (config-env-has-binding? cfg1 "hello"))

  (define-values (cfg2 _rt2 _status2 values2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx
                  "(sh-run/string (sh-cmd \"echo\" \"captured\"))"))
  (check-equal? err2 "")
  (check-equal? out2 "")
  (check-equal? values2 (list "captured\n"))
  (check-true (eq? cfg2 cfg1))

  ;; stderr is not swallowed: it follows the normal error-port rules.
  (define-values (_cfg3 _rt3 _status3 values3 _fx3 _out3 err3)
    (capture-eval cfg1 rt0 rctx
                  "(sh-run/string (sh-cmd \"cd\" \"/definitely-no-such-dir\"))"))
  (check-equal? values3 (list ""))
  (check-true (regexp-match? #rx"No such directory" err3))

  ;; sh-run/capture returns status/stdout/stderr separately.
  (define-values (_cfg4 _rt4 _status4 values4 _fx4 _out4 err4)
    (capture-eval
     cfg1 rt0 rctx
     (string-append
      "(call-with-values\n"
      "  (lambda () (sh-run/capture\n"
      "    (sh-seq (sh-cmd \"echo\" \"out\")\n"
      "            (sh-cmd \"cd\" \"/definitely-no-such-dir\"))))\n"
      "  list)")))
  (define captured (last values4))
  (check-equal? (list-ref captured 0) 1)
  (check-equal? (list-ref captured 1) "out\n")
  (check-true (regexp-match? #rx"No such directory" (list-ref captured 2))))

(test-case "define-sh-lambda lifts pure Racket return values without make-comp"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define-sh-lambda (up (who string #:positional? #t))\n"
      "  (string-upcase who))\n"
      "(bind-shell-command \"up\" up)\n"
      "(define-sh-lambda (check (n integer #:positional? #t))\n"
      "  (if (> n 0) 0 3))\n"
      "(bind-shell-command \"check\" check)\n"
      "(define-sh-lambda (pair-out x)\n"
      "  (values 4 (string-append \"out:\" x \"\\n\")))\n"
      "(bind-shell-command \"pair-out\" pair-out)\n"
      "(define-sh-lambda (lazy x)\n"
      "  (sh-cmd \"echo\" (string-upcase x)))\n"
      "(bind-shell-command \"lazy\" lazy)")))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? out1 "")
  (check-true (config-env-has-binding? cfg1 "up"))
  (check-true (config-env-has-binding? cfg1 "check"))
  (check-true (config-env-has-binding? cfg1 "pair-out"))
  (check-true (config-env-has-binding? cfg1 "lazy"))

  ;; string result => stdout as-is, status 0
  (define-values (_c2 _r2 st2 vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(sh-run (sh-cmd \"up\" \"hello\"))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "HELLO")
  (check-equal? vals2 (list 0))

  ;; typed integer param + integer return => status
  (define-values (_c3 _r3 st3 vals3 _fx3 out3 err3)
    (capture-eval cfg1 rt0 rctx "(sh-run (sh-cmd \"check\" \"5\"))"))
  (check-equal? st3 0)
  (check-equal? err3 "")
  (check-equal? out3 "")
  (check-equal? vals3 (list 0))
  (define-values (_c4 _r4 st4 vals4 _fx4 _out4 err4)
    (capture-eval cfg1 rt0 rctx "(sh-run (sh-cmd \"check\" \"0\"))"))
  (check-equal? st4 3)
  (check-equal? err4 "")
  (check-equal? vals4 (list 3))

  ;; (values status output)
  (define-values (_c5 _r5 st5 vals5 _fx5 out5 err5)
    (capture-eval cfg1 rt0 rctx "(sh-run (sh-cmd \"pair-out\" \"x\"))"))
  (check-equal? st5 4)
  (check-equal? err5 "")
  (check-equal? out5 "out:x\n")
  (check-equal? vals5 (list 4))

  ;; returning a sh-comp keeps full shell composition
  (define-values (_c6 _r6 st6 vals6 _fx6 out6 err6)
    (capture-eval cfg1 rt0 rctx "(sh-run (sh-cmd \"lazy\" \"hi\"))"))
  (check-equal? st6 0)
  (check-equal? err6 "")
  (check-equal? out6 "HI\n")
  (check-equal? vals6 (list 0))

  ;; definition survives snapshot/restore as source (no closure stored)
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (define host0 (make-host (λ (_argv _env _cwd _io) 0)))
  (define out7 (open-output-string))
  (define err7 (open-output-string))
  (define io7 (io-ports (open-input-string "") out7 err7))
  (define-values (_c7 _r7 st7 _fx7)
    (run-source restored rt0 (make-racket-context) "up hello"
                #:io io7 #:host host0))
  (check-equal? st7 0)
  (check-equal? (get-output-string err7) "")
  (check-equal? (get-output-string out7) "HELLO"))

(test-case "evaluator error stops and reports status 1"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx "(error \"boom\")"))
  (check-equal? status1 1)
  (check-true (regexp-match? #rx"boom" err1))
  (check-true (config-env=? cfg0 cfg1)))

(test-case "session-eval-repl threads config/runtime through session"
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define sess0 (make-session #:io io
                              #:host (make-host (λ (_argv _env _cwd _io) 0))
                              #:runtime-env (initial-runtime-env
                                             #:cwd "/tmp"
                                             #:env (hash))))
  (define-values (sess1 status vals effects)
    (session-eval-repl
     sess0
     "(define-sh (hello who) (sh-cmd \"echo\" who))\n(sh-run (sh-cmd \"export\" \"S=1\"))\n42"))
  (check-equal? status 0)
  (check-equal? (length vals) 3)
  (check-true (sh-def-value? (car vals)))
  (check-equal? (cdr vals) '(0 42))
  (check-true (pair? effects))
  (check-true (config-env-has-def? (session-config-env sess1) 'hello))
  (check-equal? (config-env-var (session-config-env sess1) "S") "1")
  (check-equal? (runtime-env-cwd (session-runtime-env sess1)) "/tmp")
  (check-equal? (get-output-string err) ""))

(test-case "repl session exposes curated user API, not raw config-env table internals"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define-values (_cfg _rt status values _fx _out err)
    (capture-eval
     default-config-env rt0 (make-racket-context)
     (string-append
      "(list (procedure? sh-cmd)\n"
      "      (procedure? env-add)\n"
      "      (env? (current-env))\n"
      "      (with-handlers ([exn:fail? (lambda (_e) 'hidden)])\n"
      "        (eval 'config-env-command-defs))\n"
      "      (with-handlers ([exn:fail? (lambda (_e) 'hidden)])\n"
      "        (eval 'config-env-var-table)))")))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? (last values) (list #t #t #t 'hidden 'hidden)))

(test-case "sh-parse builds lazy shell computations usable from define-sh"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))

  ;; Direct repl value is a lazy computation; sh-run executes it.
  (define-values (_cfg-v _rt-v status-v values-v _fx-v out-v err-v)
    (capture-eval cfg0 rt0 rctx
                  "(define a (sh-parse \"echo hello\"))\n(sh-run a)"))
  (check-equal? status-v 0)
  (check-equal? err-v "")
  (check-equal? out-v "hello\n")
  (check-equal? values-v (list (void) 0))

  ;; Zero-param define-sh shorthand accepts sh-parse directly, and the
  ;; resulting definition is separately bindable to a shell command name.
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (cfg1 rt1 status1 _values1 _fx1)
    (eval-repl-source
     cfg0 rt0 rctx
     "(define-sh lscat (sh-parse \"echo ok\"))\n(bind-shell-command \"lscat\" lscat)"
     #:io io
     #:host (make-host (λ (_argv _env _cwd _io) 0))))
  (check-equal? status1 0)
  (check-equal? (get-output-string err) "")
  (check-equal? (get-output-string out) "")
  (check-true (config-env-has-def? cfg1 'lscat))
  (check-true (config-env-has-binding? cfg1 "lscat"))

  ;; repl call
  (define-values (_c2 _r2 st2 vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt1 rctx "(sh-run (lscat))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "ok\n")
  (check-equal? vals2 (list 0))

  ;; shell call through the binding
  (define out3 (open-output-string))
  (define err3 (open-output-string))
  (define io3 (io-ports (open-input-string "") out3 err3))
  (define host0 (make-host (λ (_argv _env _cwd _io) 0)))
  (define-values (cfg3 rt3 st3 _fx3)
    (run-source cfg1 rt1 rctx "lscat" #:io io3 #:host host0))
  (check-equal? st3 0)
  (check-equal? (get-output-string err3) "")
  (check-equal? (get-output-string out3) "ok\n")
  (check-true (eq? cfg3 cfg1))
  (check-true (eq? rt3 rt1))

  ;; Definition survives snapshot/restore because body is source, not closure.
  (define restored (config-env-from-snapshot (config-env-snapshot cfg3)))
  (define out4 (open-output-string))
  (define err4 (open-output-string))
  (define io4 (io-ports (open-input-string "") out4 err4))
  (define-values (_c4 _r4 st4 _fx4)
    (run-source restored rt1 (make-racket-context) "lscat"
                #:io io4 #:host host0))
  (check-equal? st4 0)
  (check-equal? (get-output-string err4) "")
  (check-equal? (get-output-string out4) "ok\n"))

(test-case "sh-parse formats ~a placeholders from extra arguments in order"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(define-sh (say who) (sh-parse \"echo hello ~a\" who))\n(bind-shell-command \"say\" say)"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  ;; repl call with a parameter
  (define-values (_c2 _r2 st2 _vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(sh-run (say \"world\"))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "hello world\n")
  ;; shell call through the binding
  (define out3 (open-output-string))
  (define err3 (open-output-string))
  (define io3 (io-ports (open-input-string "") out3 err3))
  (define-values (_c3 _r3 st3 _fx3)
    (run-source cfg1 rt0 rctx "say shell"
                #:io io3
                #:host (make-host (λ (_argv _env _cwd _io) 0))))
  (check-equal? st3 0)
  (check-equal? (get-output-string err3) "")
  (check-equal? (get-output-string out3) "hello shell\n")
  ;; multiple ~a placeholders bind positionally like Racket format
  (define-values (_c4 _r4 st4 _vals4 _fx4 out4 err4)
    (capture-eval cfg1 rt0 rctx
                  "(sh-run (sh-parse \"echo ~a-~a\" \"left\" 42))"))
  (check-equal? st4 0)
  (check-equal? err4 "")
  (check-equal? out4 "left-42\n"))

(test-case "sh-parse is pure and uses the implemented syntax subset"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))

  (check-true (list? (sh-parse-ast "echo $'x'")))
  (define-values (_c1 _r1 st1 _vals1 _fx1 out1 err1)
    (capture-eval default-config-env rt0 rctx
                  "(sh-run (sh-parse \"echo $'x'\"))"))
  (check-equal? st1 0)
  (check-equal? err1 "")
  (check-equal? out1 "x\n")

  ;; Unimplemented syntax fails at parse time, not at execution.
  (check-exn exn:fail? (λ () (sh-parse-ast "echo ${x/a/b}")))
  (check-exn exn:fail? (λ () (sh-parse "echo ${x/a/b}")))

  (define-values (_c2 _r2 st2 _vals2 _fx2 out2 err2)
    (capture-eval default-config-env rt0 rctx
                  "(sh-run (sh-parse \"echo ~a\" \"ok\"))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "ok\n"))

(test-case "documented snapshot/diff/runtime/sh-def-value APIs are reachable in repl"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx _out err)
    (capture-eval
     default-config-env rt0 rctx
     (string-append
      "(define v (define-sh (tmp x) (sh-cmd \"echo\" x)))\n"
      "(define cfg (env-config (env-empty)))\n"
      "(define snap (config-env-snapshot cfg))\n"
      "(define restored (config-env-from-snapshot snap))\n"
      "(list (sh-def-value? v)\n"
      "      (string? (config-env-digest restored))\n"
      "      (config-env=? cfg restored)\n"
      "      (config-diff-empty? (config-env-diff cfg restored))\n"
      "      (runtime-env? (initial-runtime-env))\n"
      "      (runtime-env-cwd (initial-runtime-env #:cwd \"/tmp\"))\n"
      "      (string? (sh-quote \"a||b\")))\n")))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? (last values)
                (list #t #t #t #t #t "/tmp" #t)))

(test-case "sh-quote keeps special characters and || as one shell word"
  (check-equal? (sh-quote "") "''")
  (check-equal? (sh-quote "plain-1") "plain-1")
  (check-equal? (sh-quote "a||b") "'a||b'")
  (check-equal? (sh-quote "a b;$HOME") "'a b;$HOME'")
  (check-equal? (sh-quote "a'b") "'a'\\''b'")
  ;; NAME=VALUE is quoted so it cannot turn into an assignment at command position
  (check-equal? (sh-quote "FOO=bar") "'FOO=bar'")
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _vals1 _fx1 _out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     "(define-sh (say v) (sh-parse \"echo ~a\" (sh-quote v)))\n(bind-shell-command \"say\" say)"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  ;; The quoted parameter containing || reaches echo as one literal argument
  ;; instead of turning into a shell OR operator.
  (define-values (_c2 _r2 st2 _vals2 _fx2 out2 err2)
    (capture-eval cfg1 rt0 rctx "(sh-run (say \"a||b\"))"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "a||b\n")
  ;; Quoting also protects spaces, semicolons and variable markers.
  (define-values (_c3 _r3 st3 _vals3 _fx3 out3 err3)
    (capture-eval cfg1 rt0 rctx "(sh-run (say \"x y;$HOME\"))"))
  (check-equal? st3 0)
  (check-equal? err3 "")
  (check-equal? out3 "x y;$HOME\n"))

(test-case "legacy shell-parse aliases remain compatible"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  ;; Direct aliases still exist for existing snapshots/config bodies.
  (check-true (list? (shell-parse-ast "echo legacy")))
  (check-true (sh-comp? (shell-parse "echo legacy")))
  ;; Old repl bodies containing shell-parse still evaluate.
  (define-values (_c _r st _vals _fx out err)
    (capture-eval default-config-env rt0 rctx
                  "(sh-run (shell-parse \"echo legacy\"))"))
  (check-equal? st 0)
  (check-equal? err "")
  (check-equal? out "legacy\n"))

(test-case "sh-pipe is available in repl and pipes stage stdout"
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define rt
    (initial-runtime-env #:cwd "/tmp"
                         #:env (hash "PATH" "/usr/bin:/bin")))
  (define-values (_cfg _rt status _values _fx)
    (eval-repl-source
     default-config-env rt (make-racket-context)
     "(sh-run (sh-pipe (sh-cmd \"echo\" \"hello\") (sh-parse \"tr a-z A-Z\")))"
     #:io io
     #:host default-host))
  (check-equal? status 0)
  (check-equal? (get-output-string err) "")
  (check-equal? (get-output-string out) "HELLO\n"))

(test-case "print-env reports categorized config/runtime/racket environment"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin" "HOME" "/tmp")))
  (define rctx (make-racket-context #:requires '(racket/string)))
  (define-values (_cfg _rt status _values _fx out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define-sh (greet who) (sh-cmd \"echo\" who))\n"
      "(bind-shell-command \"greet-who\" greet)\n"
      "(sh-run (sh-cmd \"export\" \"FOO=bar\"))\n"
      "(require racket/string)\n"
      "(print-env)")))
  (check-equal? status 0)
  (check-equal? err "")
  ;; default #:color? 'auto on a string port produces plain, indented text
  (check-false (regexp-match? #rx"\u001b\\[" out))
  (check-true (regexp-match? #rx"session digest=[0-9a-f]+" out))
  (check-true (regexp-match? #rx"  vars\\(1\\)" out))
  (check-true (regexp-match? #rx"    FOO=\"bar\"" out))
  (check-true (regexp-match? #rx"  exp\\(1\\)" out))
  (check-true (regexp-match? #rx"  repl\\(1\\)" out))
  (check-true (regexp-match? #rx"    greet\\(who\\) = \\(sh-cmd" out))
  (check-true (regexp-match? #rx"    greet\\(who\\) .* \\[sh-def\\]" out))
  (check-true (regexp-match? #rx"  bind\\(1\\)" out))
  (check-true (regexp-match? #rx"    \"greet-who\" → \"greet\" \\[sh-def\\]" out))
  (check-true (regexp-match? #rx"  runtime" out))
  (check-true (regexp-match? #rx"cwd[ ]+=[ ]+\"/tmp\"" out))
  (check-true (regexp-match? #rx"  inherited\\(2\\)" out))
  (check-true (regexp-match? #rx"    PATH=\"/bin\"" out))
  (check-true (regexp-match? #rx"  racket" out))
  (check-true (regexp-match? #rx"requires[ ]+=[ ]+\\(racket/string\\)" out)))

(test-case "env-add combines env snapshot values (right-biased overlay)"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define base (env-set-var (current-env) \"A\" \"1\"))\n"
      "(define base2 (env-set-exported base \"A\" #t))\n"
      "(define base3 (env-set-var base2 \"B\" \"2\"))\n"
      "(define e1 (env-set-var (env-empty) \"A\" \"x\"))\n"
      "(define e2 (env-set-var (env-empty) \"B\" \"y\"))\n"
      "(define e3 (env-set-var (env-empty) \"A\" \"z\"))\n"
      "(define merged (env-add e1 e2 e3))\n"
      "(define sub (env-sub base3 'var \"A\"))\n"
      "(define sub2 (env-sub base3 'export \"A\"))\n"
      "(define bound (env-bind-shell-command base3 \"myecho\" 'echo))\n"
      "(define unbound (env-sub bound 'binding \"myecho\"))\n"
      "(list (env-ref 'var base2 \"A\")\n"
      "      (env-ref base2 'vars \"A\")\n"
      "      (env-ref 'vars merged)\n"
      "      (env-ref 'exports base2)\n"
      "      (env-ref 'var sub \"A\")\n"
      "      (env-ref 'var base3 \"B\")\n"
      "      (env-ref 'export sub2 \"A\")\n"
      "      (command-ref? (env-ref 'binding bound \"myecho\"))\n"
      "      (env-ref 'binding unbound \"myecho\")\n"
      "      (env? merged))")))
  (check-equal? status 0)
  (check-true (regexp-match? #rx"env-add overrides vars" err))
  (check-equal? out "")
  (define v (last values))
  (check-equal? (list-ref v 0) "1")
  (check-equal? (list-ref v 1) "1")
  (check-equal? (list-ref v 2) (hash "A" "z" "B" "y"))
  (check-equal? (list-ref v 3) '("A"))
  (check-false (list-ref v 4))
  (check-equal? (list-ref v 5) "2") ; base3 immutable / not mutated by env-sub
  (check-false (list-ref v 6))
  (check-true (list-ref v 7))
  (check-false (list-ref v 8))
  (check-true (list-ref v 9)))

(test-case "env-ref slices separate vars, repl funcs, and shell funcs"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx _out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define e0 (env-set-var (env-empty) \"V\" \"1\"))\n"
      "(define e1 (env-define-sh e0 '(myfn who) '(sh-cmd \"echo\" who)))\n"
      "(define e2 (env-set-def e1 'shellcmd (make-external-spec \"ls\")))\n"
      "(define e3 (env-bind-shell-command e2 \"myfn\" 'myfn))\n"
      "(define e4 (env-bind-shell-command e3 \"shellcmd\" 'shellcmd))\n"
      "(define shell-part (env-ref-shell e4))\n"
      "(define vals (env-ref-vars e4))\n"
      "(define sfun (env-ref-repl-func e4))\n"
      "(define shfn (env-ref-shell-func e4))\n"
      "(list (env-ref 'var vals \"V\")\n"
      "      (env-ref 'var shell-part \"V\")\n"
      "      (command-spec-kind (env-ref 'def sfun 'myfn))\n"
      "      (env-ref 'def shell-part 'myfn)\n"
      "      (config-env-has-def? (env-config shell-part) 'myfn)\n"
      "      (command-ref? (env-ref 'binding shfn \"shellcmd\"))\n"
      "      (command-spec-kind (env-ref 'def shfn 'shellcmd))\n"
      "      (command-spec-kind (env-ref 'def shell-part 'shellcmd))\n"
      "      (env-ref 'def vals 'myfn))")))
  (check-equal? status 0)
  (check-equal? err "")
  (define v (last values))
  (check-equal? (list-ref v 0) "1")
  (check-equal? (list-ref v 1) "1")
  (check-equal? (list-ref v 2) 'sh-def)
  (check-false (list-ref v 3))
  (check-false (list-ref v 4))
  (check-true (list-ref v 5))
  (check-equal? (list-ref v 6) 'external)
  (check-equal? (list-ref v 7) 'external)
  (check-false (list-ref v 8)))

(test-case "load-env/save-env/env-use share snapshots without touching runtime"
  (define snap-path
    (path->string (make-temporary-file "magicsh-env-snap-~a")))
  (dynamic-wind
    void
    (λ ()
      (define cfg0 default-config-env)
      (define rt0 (initial-runtime-env #:cwd "/tmp"
                                       #:env (hash "PATH" "/bin")))
      (define rctx (make-racket-context))
      (define src
        (string-append
         "(define custom (env-set-exported-var (env-empty) \"SHARED\" \"yes\"))\n"
         "(save-env custom " (format "~s" snap-path) ")\n"
         "(define loaded (load-env " (format "~s" snap-path) "))\n"
         "(env-use loaded)\n"
         "(env-ref 'var (current-env) \"SHARED\")"))
      (define-values (cfg1 rt1 status values1 _fx out err)
        (capture-eval cfg0 rt0 rctx src))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "")
      (check-equal? (last values1) "yes")
      (check-equal? (config-env-var cfg1 "SHARED") "yes")
      (check-true (config-env-exported? cfg1 "SHARED"))
      (check-true (eq? rt1 rt0))
      ;; Save current env with the one-argument form and reload it.
      (define snap2
        (string-append snap-path ".copy"))
      (dynamic-wind
        void
        (λ ()
          (define-values (_cfg2 _rt2 st2 vals2 _fx2 _out2 err2)
            (capture-eval cfg0 rt0 (make-racket-context)
                          (string-append
                           "(env-use (env-set-var (current-env) \"K\" \"V\"))\n"
                           "(save-env " (format "~s" snap2) ")\n"
                           "(env-use (env-empty))\n"
                           "(env-use (load-env " (format "~s" snap2) "))\n"
                           "(list (env-ref 'var (current-env) \"K\"))")))
          (check-equal? st2 0)
          (check-equal? err2 "")
          (check-equal? (last vals2) '("V")))
        (λ () (with-handlers ([exn? void]) (delete-file snap2)))))
    (λ () (with-handlers ([exn? void]) (delete-file snap-path)))))

(test-case "print-save-env prints saved snapshots canonically with newline handling"
  (define snap-path
    (path->string (make-temporary-file "magicsh-print-env-~a")))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
      (define-values (_cfg _rt status values _fx out err)
        (capture-eval
         default-config-env rt0 (make-racket-context)
         (string-append
          "(define e (env-set-exported-var (env-set-var (env-empty) \"MULTI\" \"line1\\nline2\") \"SHARED\" \"yes\"))\n"
          "(save-env e " (format "~s" snap-path) ")\n"
          "(print-save-env " (format "~s" snap-path) " #:color? #f)\n")))
      (check-equal? status 0)
      (check-equal? err "")
      ;; canonical env-print layout: digest header, indented sections/entries,
      ;; embedded newlines escaped as \n, every line newline-terminated.
      (check-true (regexp-match? #rx"^env digest=[0-9a-f]+\n" out))
      (check-true (string-contains? out "    MULTI=\"line1\\nline2\"\n"))
      (check-true (string-contains? out "    SHARED=\"yes\"\n"))
      (check-true (string-suffix? out "\n"))
      (check-false (string-contains? out "#<env"))
      ;; print-save-env returns void, never leaking an env struct top-level.
      (check-true (void? (last values))))
    (λ () (with-handlers ([exn? void]) (delete-file snap-path)))))

(test-case "print-save-env without path prints current session env"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
  (define-values (_cfg _rt status values _fx out err)
    (capture-eval
     default-config-env rt0 (make-racket-context)
     (string-append
      "(env-use (env-set-exported-var (env-empty) \"CURRENT_ONLY\" \"1\"))\n"
      "(print-save-env \"\" #:color? #f)\n")))
  (check-equal? status 0)
  (check-equal? err "")
  (check-true (regexp-match? #rx"^session digest=[0-9a-f]+\n" out))
  (check-true (string-contains? out "    CURRENT_ONLY=\"1\"\n"))
  (check-true (void? (last values))))

(test-case "env entry modification helpers stay separate from env-add"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx _out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define e0 (env-empty))\n"
      "(define e1 (env-set-meta e0 (hash 'author \"me\")))\n"
      "(define e2 (env-define-sh e1 '(hello who) '(sh-cmd \"echo\" who)))\n"
      "(define e3 (env-bind-shell-command e2 \"hello\" 'hello))\n"
      "(define d (env-digest e3))\n"
      "(list (env-ref 'meta e3 'author)\n"
      "      (command-spec-kind (env-ref 'def e3 'hello))\n"
      "      (env-ref 'binding e3 \"hello\")\n"
      "      (env? e3)\n"
      "      (string? d)\n"
      "      (env-ref 'var (env-remove-def e3 'hello) \"X\"))")))
  (check-equal? status 0)
  (check-equal? err "")
  (define v (last values))
  (check-equal? (list-ref v 0) "me")
  (check-equal? (list-ref v 1) 'sh-def)
  (check-true (command-ref? (list-ref v 2)))
  (check-true (list-ref v 3))
  (check-true (list-ref v 4))
  (check-false (list-ref v 5)))

(test-case "env-sub warns when the target entry does not exist"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status values _fx out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define e (env-set-var (env-empty) \"A\" \"1\"))\n"
      "(define e1 (env-sub e 'var \"A\"))\n"
      "(define e2 (env-sub e 'var \"MISSING\"))\n"
      "(define e3 (env-sub e 'binding \"nope\"))\n"
      "(define e4 (env-sub e 'exports \"A\"))\n"
      "(define e5 (env-sub e 'meta))\n"
      "(list (env-ref 'var e1 \"A\") (env=? e e2) (env=? e e3)"
      "      (env=? e e4) (env=? e e5))")))
  (check-equal? status 0)
  (check-equal? out "")
  (check-equal? (last values) (list #f #t #t #t #t))
  (check-true (regexp-match? #rx"env-sub: no vars entry for \"MISSING\"" err))
  (check-true (regexp-match? #rx"env-sub: no bindings entry for \"nope\"" err))
  (check-true (regexp-match? #rx"env-sub: no exports entry for \"A\"" err))
  (check-true (regexp-match? #rx"env-sub: no meta entries to clear" err))
  ;; successful removal emits no warning
  (check-false (regexp-match? #rx"env-sub: no vars entry for \"A\"" err)))

(test-case "env-print prints compact colored snapshot sections"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status _values _fx out err)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define e (env-set-exported-var (env-empty) \"FOO\" \"bar\"))\n"
      "(env-print e #:color? #f)\n"
      "(env-print e #:color? #t)")))
  (check-equal? status 0)
  (check-equal? err "")
  ;; plain form: header + indented sections, exported values inline,
  ;; no leading symbols and no ANSI escapes in plain mode
  (check-true (regexp-match?
               #rx"env digest=[0-9a-f]+\n  vars\\(1\\)\n    FOO=\"bar\"\n  exp\\(1\\)\n    FOO=\"bar\"\n"
               out))
  (check-false (regexp-match? #rx"runtime" out))
  ;; explicit #:color? #t carries bright 24-bit foreground colors
  (check-true (regexp-match? #rx"\u001b\\[" out))
  (check-true (regexp-match? #rx"\u001b\\[38;2;" out)))

(test-case "env-print hides redundant canonical bindings and preserves kinds"
  (define out
    (with-output-to-string
      (λ ()
        (env-print (env-default) #:color? #f))))
  ;; plain output still distinguishes builtin and external commands by suffix
  (check-true (regexp-match? #rx"    echo \\[builtin\\]" out))
  (check-true (regexp-match? #rx"    ls \\[external\\]" out))
  ;; canonical "cd" -> cd bindings are hidden to avoid duplicating shell
  (check-false (regexp-match? #rx"  bind\\(" out))
  ;; #:all? restores the full binding table
  (define all-out
    (with-output-to-string
      (λ ()
        (env-print (env-default) #:color? #f #:all? #t))))
  (check-true (regexp-match? #rx"  bind\\([0-9]+\\)" all-out))
  (check-true (regexp-match? #rx"    \"ls\" → \"ls\" \\[external\\]" all-out)))

(test-case "env-print supports section filtering, truncation, and plain env->lines"
  (define e (env-set-exported-var
             (env-set-exported-var (env-empty) "A" "short")
             "LONG" (make-string 30 #\x)))
  (define filtered
    (with-output-to-string
      (λ ()
        (env-print e #:color? #f #:sections '(vars) #:max-width 12))))
  (check-true (regexp-match? #rx"  vars\\(2\\)" filtered))
  (check-true (regexp-match? #rx"    A=\"short\"" filtered))
  (check-true (regexp-match? #rx"    LONG=\"xxxxxxxxx…\"" filtered))
  (check-false (regexp-match? #rx"exp\\(" filtered))
  (check-false (regexp-match? #rx"\u001b\\[" filtered))
  ;; #:max-entries caps a section and reports the hidden count
  (define limited
    (with-output-to-string
      (λ ()
        (env-print e #:color? #f #:sections '(vars) #:max-entries 1))))
  (check-true (regexp-match? #rx"    A=\"short\"" limited))
  (check-false (regexp-match? #rx"LONG=" limited))
  (check-true (regexp-match? #rx"    … 1 more" limited))
  ;; env->lines is always plain text and accepts the same filters
  (define lines (env->lines e #:sections '(exp) #:max-width 12))
  (check-equal? lines
                (list (format "env digest=~a"
                              (substring (env-digest e) 0 12))
                      "  exp(2)"
                      "    A=\"short\""
                      "    LONG=\"xxxxxxxxx…\"")))

(test-case "set-command-doc! writes docs into current config-env only"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 rt1 status1 values1 effects1 out1 err1)
    (capture-eval
     cfg0 rt0 rctx
     (string-append
      "(define greet (define-sh (greet who) (sh-cmd \"echo\" who)))\n"
      "(bind-shell-command \"greet\" greet)\n"
      "(set-command-doc! \"greet\" \"Greet WHO from the session.\")\n"
      "(set-command-doc! greet \"Line one\\nLine two\")")))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? out1 "")
  (check-true (eq? rt1 rt0))
  (define spec (config-env-command-spec cfg1 "greet"))
  (define doc (command-spec-doc spec))
  (check-equal? doc "Line one\nLine two")
  ;; config docs are a config change and use the documented key path.
  (check-equal? (config-env-command-doc cfg1 "greet") doc)
  (check-true (ormap (λ (e) (eq? (effect-kind e) 'config/set-command-doc))
                     effects1))
  ;; Snapshot keeps the doc.
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (check-equal? (config-env-command-doc restored "greet") doc)
  ;; Removing docs uses a dedicated function and restores generated-only docs.
  (define-values (cfg2 _rt2 status2 _vals2 _fx2 _out2 err2)
    (capture-eval cfg1 rt0 rctx "(remove-command-doc! 'greet)"))
  (check-equal? status2 0)
  (check-equal? err2 "")
  (check-false (command-spec-doc (config-env-def cfg2 'greet))))
