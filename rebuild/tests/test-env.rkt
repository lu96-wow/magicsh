#lang racket

;;; Unit tests for the pure config-env / runtime-env / snapshot layer.

(require rackunit
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/effective.rkt"
         "../magicsh/env/snapshot.rkt")
(require "../magicsh/ui/display-profile.rkt")

(test-case "default config-env exposes core builtins and external commands"
  (check-true (config-env-has-def? default-config-env 'echo))
  (check-true (config-env-has-binding? default-config-env "echo"))
  (check-true (config-env-has-binding? default-config-env ":"))
  (define ls-spec (config-env-command-spec default-config-env "ls"))
  (check-true (command-spec? ls-spec))
  (check-equal? (command-spec-kind ls-spec) 'external)
  (check-equal? (command-spec-payload ls-spec) "ls"))

(test-case "define-sh writes only command-defs"
  (define cfg0 default-config-env)
  (define cfg1 (config-env-define-sh cfg0 '(greet who)
                                      '(sh-cmd "echo" who)))
  (check-true (config-env-has-def? cfg1 'greet))
  (check-false (config-env-has-binding? cfg1 "greet-who"))
  (check-equal? (config-env-binding-keys cfg1)
                (config-env-binding-keys cfg0))
  (define diff (config-env-diff cfg0 cfg1))
  (check-equal? (config-diff-added-defs diff) '(greet))
  (check-equal? (config-diff-added-bindings diff) '())
  (check-equal? (config-diff-removed-bindings diff) '()))

(test-case "bind-shell-command writes only shell-bindings"
  (define cfg0 default-config-env)
  (define cfg1 (config-env-define-sh cfg0 '(greet who)
                                      '(sh-cmd "echo" who)))
  (define cfg2 (config-env-bind-shell-command cfg1 "greet-who" 'greet))
  (check-true (config-env-has-binding? cfg2 "greet-who"))
  (check-equal? (config-env-def-keys cfg2) (config-env-def-keys cfg1))
  (check-equal? (config-env-command-spec cfg2 "greet-who")
                (config-env-def cfg2 'greet))
  (define diff (config-env-diff cfg1 cfg2))
  (check-equal? (config-diff-added-defs diff) '())
  (check-equal? (config-diff-removed-defs diff) '())
  (check-equal? (config-diff-changed-defs diff) '())
  (check-equal? (config-diff-added-bindings diff) '("greet-who"))
  (check-equal? (config-diff-removed-bindings diff) '()))

(test-case "shell binding follows redefinition; capture stays stable"
  (define cfg0 (config-env-define-sh default-config-env
                                     '(greet who)
                                     '(sh-cmd "echo" "v1" who)))
  (define cfg1 (config-env-bind-shell-command cfg0 "greet-who" 'greet))
  (define cfg2 (config-env-define-sh cfg1
                                     '(greet who)
                                     '(sh-cmd "echo" "v2" who)))
  (define v2-spec (config-env-command-spec cfg2 "greet-who"))
  (check-equal? (sh-def-source-body (command-spec-payload v2-spec))
                '((sh-cmd "echo" "v2" who)))
  ;; captured ref keeps the old spec
  (define old-spec (config-env-def cfg1 'greet))
  (define cfg-captured
    (config-env-bind-shell-command cfg2 "greet-v1" (capture-ref old-spec)))
  (define v1-spec (config-env-command-spec cfg-captured "greet-v1"))
  (check-equal? (sh-def-source-body (command-spec-payload v1-spec))
                '((sh-cmd "echo" "v1" who))))

(test-case "unbind tombstone wins in overlay"
  (define tomb (config-env-unbind-shell-command empty-config-env "ls"))
  (define cfg (config-env-overlay default-config-env tomb))
  (check-false (config-env-has-binding? cfg "ls"))
  (check-true (config-env-has-binding? cfg "echo"))
  (define diff (config-env-diff default-config-env cfg))
  (check-equal? (config-diff-removed-bindings diff) '("ls")))

(test-case "config-env snapshot roundtrip and digest"
  (define cfg0 (config-env-define-sh default-config-env
                                     '(greet who)
                                     '(sh-cmd "echo" who)
                                     '(sh-cmd "pwd")))
  (define cfg1 (config-env-bind-shell-command cfg0 "greet-who" 'greet))
  (define cfg2 (config-env-set-exported-var cfg1 "FOO" "bar"))
  (define snap (config-env-snapshot cfg2))
  (define restored (config-env-from-snapshot snap))
  (check-true (config-env=? cfg2 restored))
  (check-equal? (config-env-digest cfg2) (config-env-digest restored))
  (define snap2 (sexpr->config-snapshot (config-snapshot->sexpr snap)))
  (check-true (config-env=? cfg2 (config-env-from-snapshot snap2)))
  (check-equal? (config-env-var restored "FOO") "bar")
  (check-true (config-env-exported? restored "FOO")))

(test-case "runtime-env is separate and immutable"
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin" "DROP" "x")))
  (define rt1 (runtime-env-with-cwd rt0 "/"))
  (check-equal? (runtime-env-cwd rt0) "/tmp")
  (check-equal? (runtime-env-cwd rt1) "/")
  (check-equal? (runtime-env-previous-cwd
                 (runtime-env-with-previous-cwd rt1 "/tmp"))
                "/tmp"))

(test-case "effective process env uses inherited env + exports + tombstones"
  (define rt (initial-runtime-env #:cwd "/work"
                                  #:env (hash "PATH" "/bin"
                                              "FOO" "old"
                                              "DROP" "x")
                                  #:previous-cwd "/old"))
  (define cfg0 (config-env-set-var default-config-env "LOCAL" "local"))
  (define cfg1 (config-env-set-exported-var cfg0 "FOO" "new"))
  (define cfg2 (config-env-unset-var cfg1 "DROP"))
  (define env (effective-process-env cfg2 rt))
  (check-equal? (hash-ref env "FOO") "new")
  (check-equal? (hash-ref env "PATH") "/bin")
  (check-equal? (hash-ref env "PWD") "/work")
  (check-equal? (hash-ref env "OLDPWD") "/old")
  (check-false (hash-ref env "LOCAL" #f))
  (check-false (hash-ref env "DROP" #f))
  (define cfg3 (config-env-bind-shell-command cfg2 "x" (capture-ref
                                                        (config-env-command-spec default-config-env "echo"))))
  (check-true (config-env-has-binding? cfg3 "x")))

(test-case "display profile overlay is pure and right-biased"
  (define custom
    (display-profile (hash 'accent 'bright)
                     (hash 'shell 'my-shell)
                     (hash 'shell 'my-keymap)
                     (hash 'custom 'custom-mode)
                     (list 'my-panel)
                     (hash 'env 'display-env)
                     (hash 'resize 'handler)
                     (hash 'profile 'custom)))
  (define p (display-profile-overlay default-display-profile custom))
  (check-equal? (display-profile-theme-ref p 'accent) 'bright)
  (check-equal? (display-profile-theme-ref p 'error) 'default)
  (check-equal? (display-profile-prompt-ref p 'shell) 'my-shell)
  (check-equal? (display-profile-prompt-ref p 'sexp) 'default-sexp-prompt)
  (check-equal? (display-profile-panels p) '(my-panel))
  (check-equal? (display-profile-input-mode-ref p 'custom) 'custom-mode)
  ;; base untouched
  (check-equal? (display-profile-theme-ref default-display-profile 'accent)
                'default))
