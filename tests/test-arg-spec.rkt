#lang racket

;;; Tests for declarative command argument binding (option/value pairs,
;;; position-independent options, literal aliases, typed values).

(require rackunit
         racket/port
         racket/string
         "../magicsh/env/arg-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/runner.rkt"
         "../magicsh/repl/evaluator.rkt"
         "../magicsh/repl/value.rkt")

(define (bound specs argv)
  (define parsed (parse-param-specs specs))
  (define-values (values-list err) (bind-argv parsed argv))
  (values values-list err))

(define (check-bound specs argv expected)
  (define-values (values-list err) (bound specs argv))
  (check-false err)
  (check-equal? values-list expected))

(define (check-bind-error specs argv pattern)
  (define-values (values-list err) (bound specs argv))
  (check-equal? values-list '())
  (check-not-false err)
  (check-true (regexp-match? pattern err)
              (format "expected ~a to match ~a" err pattern)))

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

(test-case "typed options bind position-independently with literal aliases"
  (define specs
    '((a integer #:aliases ("-a" "--alpha" "a"))
      (b string #:aliases ("-b" "--beta" "b"))
      (v flag #:aliases ("-v" "--verbose" "v"))))
  (check-bound specs '("-a" "10" "-b" "hello") '(10 "hello" #f))
  ;; aliases are matched literally and option order is irrelevant
  (check-bound specs '("a" "10" "b" "hello") '(10 "hello" #f))
  (check-bound specs '("b" "hello" "a" "10") '(10 "hello" #f))
  (check-bound specs '("-b" "hello" "--alpha" "10") '(10 "hello" #f))
  (check-bound specs '("--alpha=10" "--beta=hello") '(10 "hello" #f))
  (check-bound specs '("-a=10" "-b=hello") '(10 "hello" #f))
  ;; flags: presence is #t, inline boolean accepted
  (check-bound specs '("-v" "-a" "10" "-b" "hello") '(10 "hello" #t))
  (check-bound specs '("--verbose" "--alpha" "10" "--beta" "hello")
                '(10 "hello" #t))
  (check-bound specs '("--verbose=false" "a" "10" "b" "hello")
                '(10 "hello" #f))
  ;; repeated non-list option: last wins
  (check-bound specs '("-a" "1" "-a" "2" "-b" "x") '(2 "x" #f)))

(test-case "option aliases match exactly; no dash normalization"
  ;; No alias declaration: parameter name itself is the literal alias.
  (define default-specs '((limit integer #:default 3)))
  (check-bound default-specs '("limit" "10") '(10))
  (check-bound default-specs '("limit=10") '(10))
  (check-bind-error default-specs '("--limit" "10") #rx"unknown option: --limit")
  (check-bind-error default-specs '("-limit" "10") #rx"unknown option: -limit")

  ;; Explicit "--limit" matches only "--limit" (and --limit=value).
  (define long-specs '((limit integer #:aliases ("--limit") #:default 3)))
  (check-bound long-specs '("--limit" "10") '(10))
  (check-bound long-specs '("--limit=10") '(10))
  (check-bind-error long-specs '("limit" "10") #rx"unexpected argument: limit")
  (check-bind-error long-specs '("-limit" "10") #rx"unknown option: -limit")

  ;; #:short/#:long/#:option are literal alias containers, not dash prefixes.
  (define keyword-specs
    '((n integer #:short "-n" #:long "--number" #:default 0)))
  (check-bound keyword-specs '("-n" "7") '(7))
  (check-bound keyword-specs '("--number" "8") '(8))
  (check-bind-error keyword-specs '("n" "7") #rx"unexpected argument: n")
  (check-bind-error keyword-specs '("--n" "7") #rx"unknown option: --n"))

(test-case "quoted alias values, defaults, enums, booleans, lists and positional args"
  (define specs
    '((mode (enum copy move) #:aliases '("-m" "mode") #:default copy)
      (ok boolean #:aliases '("--ok"))
      (tag (list string) #:aliases '("-t" "tag"))
      x
      (n integer #:positional? #t #:required? #f #:default 0)))
  (check-bound specs '("p1") '(copy #f () "p1" 0))
  (check-bound specs
               '("-m" "move" "--ok=true" "-t" "a" "tag" "b" "p1" "42")
               '(move #t ("a" "b") "p1" 42))
  ;; options may be interleaved with positional tokens
  (check-bound specs '("p1" "-m" "move")
               '(move #f () "p1" 0)))

(test-case "positional #:default implies optional unless #:required? #t"
  (define specs
    '((phrase string #:positional? #t)
      (dir path #:positional? #t #:default ".")))
  (define-values (v-only err-only) (bound specs '("hello")))
  (check-false err-only)
  (check-equal? (car v-only) "hello")
  (check-true (path? (cadr v-only)))
  (check-equal? (path->string (cadr v-only)) ".")
  (define-values (v-both err-both) (bound specs '("hello" "/tmp")))
  (check-false err-both)
  (check-true (path? (cadr v-both)))
  (check-equal? (path->string (cadr v-both)) "/tmp")
  (check-exn exn:fail?
             (λ () (parse-param-specs '((n integer #:default "not-an-int")))))
  (check-exn exn:fail?
             (λ () (parse-param-specs
                    '((n integer #:positional? #t #:default "bad"))))) )

(test-case "option errors are reported with clear messages"
  (define specs
    '((a integer #:aliases ("-a" "a") #:required? #t)
      (b string #:aliases ("-b" "b"))))
  (check-bind-error specs '("-z" "1") #rx"unknown option: -z")
  (check-bind-error specs '("-a") #rx"requires a value")
  (check-bind-error specs '("-a" "nope") #rx"expected integer")
  (check-bind-error specs '("-b" "x") #rx"missing required option: a")
  (check-bind-error specs '("-a" "1" "-b" "x" "extra") #rx"unexpected argument")
  ;; -- ends option parsing; following tokens are positional
  (check-bound '((a string #:aliases ("-a")) x)
               '("--" "-a")
               '(#f "-a"))
  (check-exn exn:fail? (λ () (parse-param-specs '((a nope)))))
  ;; "-x" and "--x" are distinct literal aliases; identical strings conflict.
  (check-exn exn:fail?
             (λ () (parse-param-specs
                    '((a integer #:aliases ("-x"))
                      (b integer #:aliases ("-x"))))))
  (check-bound '((a integer #:aliases ("-x"))
                 (b integer #:aliases ("--x")))
               '("-x" "1" "--x" "2")
               '(1 2))
  (check-exn exn:fail? (λ () (parse-param-specs '((a integer #:aliases (""))))))
  (check-exn exn:fail? (λ () (parse-param-specs '((a integer #:aliases ("--"))))))
  (check-exn exn:fail? (λ () (parse-param-specs '((a integer #:aliases ("-a=b")))))))

(test-case "define-sh typed options work from shell source and survive snapshots"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define src
    (string-append
     "(define cmd\n"
     "  (define-sh (cmd\n"
     "              (a integer #:aliases '(\"-a\" \"--alpha\" \"a\"))\n"
     "              (b string #:aliases '(\"-b\" \"--beta\" \"b\"))\n"
     "              (v flag #:aliases '(\"-v\" \"verbose\")))\n"
     "    (sh-cmd \"echo\" (format \"~a|~a|~a\" a b v))))\n"
     "(bind-shell-command \"cmd\" cmd)"))
  (define-values (cfg1 rt1 status1 _vals1 _fx1 _out1 err1)
    (capture-eval cfg0 rt0 rctx src))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-true (config-env-has-binding? cfg1 "cmd"))

  (define (run-cmd cfg source)
    (define out (open-output-string))
    (define err (open-output-string))
    (define-values (_c _r status _fx)
      (run-source cfg rt1 rctx source
                  #:io (io-ports (open-input-string "") out err)
                  #:host (make-host (λ (_argv _env _cwd _io) 0))))
    (values status (get-output-string out) (get-output-string err)))

  (define-values (st2 out2 err2) (run-cmd cfg1 "cmd -b hello a 10 -v"))
  (check-equal? st2 0)
  (check-equal? err2 "")
  (check-equal? out2 "10|hello|#t\n")

  (define-values (st3 out3 err3) (run-cmd cfg1 "cmd --alpha=7 --beta x"))
  (check-equal? st3 0)
  (check-equal? err3 "")
  (check-equal? out3 "7|x|#f\n")

  (define-values (st4 _out4 err4) (run-cmd cfg1 "cmd -a nope -b x"))
  (check-equal? st4 2)
  (check-true (regexp-match? #rx"expected integer" err4))

  ;; Snapshot roundtrip keeps parameter declarations and binding behavior.
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (check-true (config-env=? cfg1 restored))
  (define-values (st5 out5 err5) (run-cmd restored "cmd b world a 42"))
  (check-equal? st5 0)
  (check-equal? err5 "")
  (check-equal? out5 "42|world|#f\n"))
