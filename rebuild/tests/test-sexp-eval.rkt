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
         "../magicsh/exec/computation.rkt"
         "../magicsh/exec/api.rkt"
         "../magicsh/sexp/evaluator.rkt"
         "../magicsh/session.rkt")

(define (capture-eval cfg rt rctx source)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (cfg* rt* status eval-values effects)
    (eval-sexp-source cfg rt rctx source
                      #:io io
                      #:host (make-host (λ (_argv _env _cwd _io) 0))))
  (values cfg* rt* status eval-values effects
          (get-output-string out)
          (get-output-string err)))

(test-case "define-sh in s-exp writes defs only; call is lazy"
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
  (check-true (void? (car values1)))

  ;; s-exp call returns a lazy computation, does not execute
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

(test-case "bind-shell-command in s-exp + sh-run through hook"
  (define cfg0
    (config-env-define-sh default-config-env '(greet who)
                          '(sh-cmd "echo" who)))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))

  (define-values (cfg1 rt1 status1 values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx
                  "(bind-shell-command \"greet-who\" greet)"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-true (config-env-has-binding? cfg1 "greet-who"))
  (check-equal? (config-env-def-keys cfg1) (config-env-def-keys cfg0))
  (check-true (eq? rt1 rt0))
  (check-equal? (length values1) 1)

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
  (check-true (config-diff-empty? (config-env-diff cfg0 cfg1))))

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
  (check-true (eq? cfg2 cfg1)))

(test-case "evaluator error stops and reports status 1"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg1 _rt1 status1 _values1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx "(error \"boom\")"))
  (check-equal? status1 1)
  (check-true (regexp-match? #rx"boom" err1))
  (check-true (config-env=? cfg0 cfg1)))

(test-case "session-eval-sexp threads config/runtime through session"
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define sess0 (make-session #:io io
                              #:host (make-host (λ (_argv _env _cwd _io) 0))
                              #:runtime-env (initial-runtime-env
                                             #:cwd "/tmp"
                                             #:env (hash))))
  (define-values (sess1 status vals effects)
    (session-eval-sexp
     sess0
     "(define-sh (hello who) (sh-cmd \"echo\" who))\n(sh-run (sh-cmd \"export\" \"S=1\"))\n42"))
  (check-equal? status 0)
  (check-equal? vals (list (void) 0 42))
  (check-true (pair? effects))
  (check-true (config-env-has-def? (session-config-env sess1) 'hello))
  (check-equal? (config-env-var (session-config-env sess1) "S") "1")
  (check-equal? (runtime-env-cwd (session-runtime-env sess1)) "/tmp")
  (check-equal? (get-output-string err) ""))
