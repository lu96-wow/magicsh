#lang racket

;;; magicsh - architecture demo (real TUI entry is repl.rkt)
;;;
;;; This is not the full TUI yet; it exercises the core session/config/execution flow
;;; against the new config-env / runtime-env / snapshot / execution boundary.

(require "magicsh/session.rkt"
         "magicsh/env/config.rkt"
         "magicsh/env/default.rkt"
         "magicsh/env/runtime.rkt"
         "magicsh/env/snapshot.rkt"
         "magicsh/env/diff.rkt"
         "magicsh/env/effective.rkt"
         "magicsh/exec/runner.rkt")

(define (section title)
  (displayln (string-append "\n== " title " ==")))

(define (demo)
  (define sess0 (make-session #:io (current-io)))
  (define cfg0 (session-config-env sess0))

  (section "config-env default bindings")
  (displayln (config-env-binding-keys cfg0))

  ;; Observation command: config/runtime stay clean.
  (section "observation command does not dirty config-env")
  (define digest0 (config-env-digest cfg0))
  (define-values (sess1 st1 fx1)
    (session-run-source sess0 "echo hello from magicsh"))
  (displayln (format "status=~a effects=~a" st1 (length fx1)))
  (displayln (format "config digest unchanged: ~a"
                     (string=? digest0
                               (config-env-digest (session-config-env sess1)))))

  ;; cd only changes runtime-env.
  (section "cd changes runtime-env only")
  (define-values (sess2 st2 _fx2)
    (session-run-source sess1 "cd /tmp"))
  (displayln (format "status=~a cwd=~a previous=~a"
                     st2
                     (runtime-env-cwd (session-runtime-env sess2))
                     (runtime-env-previous-cwd (session-runtime-env sess2))))
  (displayln (format "config-env still same value: ~a"
                     (config-env=? cfg0 (session-config-env sess2))))

  ;; define-sh then bind-shell-command are two config steps.
  (section "define-sh + bind-shell-command")
  (define cfg1
    (config-env-define-sh (session-config-env sess2) '(greet who)
                          '(sh-cmd "echo" (format "hello ~a" who))))
  (displayln (format "after define-sh, shell has greet-who? ~a"
                     (config-env-has-binding? cfg1 "greet-who")))
  (define cfg2 (config-env-bind-shell-command cfg1 "greet-who" 'greet))
  (define sess3 (struct-copy session sess2 [config-env cfg2]))
  (define-values (sess4 st4 _fx4)
    (session-run-source sess3 "greet-who rebuild"))
  (displayln (format "greet-who status=~a" st4))
  (define diff (config-env-diff default-config-env (session-config-env sess4)))
  (displayln (format "diff added-defs=~a added-bindings=~a"
                     (config-diff-added-defs diff)
                     (config-diff-added-bindings diff)))

  ;; Snapshot roundtrip does not include cwd/env/racket-context.
  (section "snapshot roundtrip")
  (define snap (config-env-snapshot (session-config-env sess4)))
  (define restored (config-env-from-snapshot snap))
  (displayln (format "snapshot digest=~a roundtrip=~a"
                     (config-snapshot-digest snap)
                     (config-env=? restored (session-config-env sess4))))
  (displayln (format "restored env FOO=~a"
                     (hash-ref (effective-process-env
                                (config-env-set-exported-var restored "FOO" "bar")
                                (session-runtime-env sess4))
                               "FOO" #f)))

  ;; s-expression evaluator: config forms + Racket-side definitions + sh-run.
  (section "s-expression evaluator")
  (define-values (sess5 st5 vals5 _fx5)
    (session-eval-repl
     sess4
     (string-append
      "(define-sh (hi who) (sh-cmd \"echo\" (format \"hi ~a\" who)))\n"
      "(bind-shell-command \"hi\" hi)\n"
      "(sh-run (sh-cmd \"hi\" \"rebuild\"))\n"
      "(define answer (* 6 7))\n"
      "answer")))
  (displayln (format "repl status=~a last-value=~a hi-bound=~a"
                     st5
                     (car (reverse vals5))
                     (config-env-has-binding? (session-config-env sess5) "hi")))

  ;; define-sh-lambda: plain Racket body, return value lifted automatically.
  (section "define-sh-lambda lifts Racket return values")
  (define-values (sess6 st6 vals6 _fx6)
    (session-eval-repl
     sess5
     (string-append
      "(define-sh-lambda (up (who string #:positional? #t))\n"
      "  (string-upcase who))\n"
      "(bind-shell-command \"up\" up)\n"
      "(define-sh-lambda (check (n integer #:positional? #t))\n"
      "  (if (> n 0) 0 3))\n"
      "(bind-shell-command \"check\" check)\n"
      "(sh-run (sh-cmd \"check\" \"0\"))\n"
      "(sh-run/string (sh-cmd \"up\" \"magic\"))")))
  (displayln (format "lambda status=~a check-status=~a up-output=~s up-bound=~a check-bound=~a"
                     st6
                     (cadr (reverse vals6))
                     (car (reverse vals6))
                     (config-env-has-binding? (session-config-env sess6) "up")
                     (config-env-has-binding? (session-config-env sess6) "check"))))

(demo)
