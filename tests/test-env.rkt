#lang racket

;;; Unit tests for the pure config-env / runtime-env / snapshot layer.

(require rackunit
         "../magicsh/env/command-spec.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/shell-state.rkt"
         "../magicsh/env/fd.rkt"
         "../magicsh/posix/options.rkt"
         "../magicsh/posix/alias.rkt"
         "../magicsh/posix/state.rkt"
         "../magicsh/env/effective.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/env/snapshot.rkt")
(require "../magicsh/ui/profile/display-profile.rkt")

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

(test-case "config-env overlay merges readonly-vars metadata additively"
  (define cfg-a (config-env-set-readonly-var empty-config-env "A"))
  (define cfg-b (config-env-set-readonly-var empty-config-env "B"))
  (define merged (config-env-overlay cfg-a cfg-b))
  (define merged-ab (config-env-overlay cfg-b cfg-a))
  (check-true (config-env-readonly? merged "A"))
  (check-true (config-env-readonly? merged "B"))
  (check-equal? (config-env-readonly-vars merged) '("A" "B"))
  (check-equal? (config-env-readonly-vars merged-ab) '("A" "B")))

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
  (check-true (config-env-exported? restored "FOO"))
  (check-equal? (config-env-var restored "MISSING" "fallback") "fallback")
  ;; New snapshots have no legacy options section.
  (check-false (assoc 'options (cdr (config-env->sexpr cfg2)))))

(test-case "legacy config snapshot with options field still loads and ignores it"
  (define base-data (config-env->sexpr empty-config-env))
  (define fields
    (map (λ (f) (if (eq? (car f) 'version) '(version 1) f))
         (cdr base-data)))
  (define legacy-data
    `(magicsh-config-env
      ,@fields
      (options ((theme "mono")))))
  (check-true (config-env=? (sexpr->config-env legacy-data)
                            empty-config-env)))

(test-case "snapshot roundtrips arbitrary list/hash/pair/vector values without tag collisions"
  (define values
    (list "plain"
          '(hash 1 2)
          '(pair 1 2)
          '(vector 1 2)
          '(tombstone)
          '(list 1 2)
          '(magicsh-list nested)
          (hash 'a 1 'b '(hash 2 3))
          (cons 1 2)
          (vector 1 '(tombstone))))
  (define cfg
    (for/fold ([c empty-config-env]) ([v (in-list values)] [i (in-naturals)])
      (config-env-set-var c (format "V~a" i) v)))
  (define restored
    (config-env-from-snapshot (config-env-snapshot cfg)))
  (check-equal? (config-env-var restored "V0") "plain")
  (check-equal? (config-env-var restored "V1") '(hash 1 2))
  (check-equal? (config-env-var restored "V2") '(pair 1 2))
  (check-equal? (config-env-var restored "V3") '(vector 1 2))
  (check-equal? (config-env-var restored "V4") '(tombstone))
  (check-equal? (config-env-var restored "V5") '(list 1 2))
  (check-equal? (config-env-var restored "V6") '(magicsh-list nested))
  (check-equal? (config-env-var restored "V7") (hash 'a 1 'b '(hash 2 3)))
  (check-equal? (config-env-var restored "V8") (cons 1 2))
  (check-equal? (config-env-var restored "V9") (vector 1 '(tombstone)))
  (check-true (config-env=? cfg restored)))

(test-case "composition command-spec survives snapshot roundtrip"
  (define spec
    (make-composition-spec
     "combo"
     '(sh-seq (sh-cmd "echo" "a") (sh-cmd "echo" "b"))))
  (define cfg0 (config-env-set-def default-config-env 'combo spec))
  (define cfg1 (config-env-bind-shell-command cfg0 "combo" 'combo))
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (define restored-spec (config-env-def restored 'combo))
  (check-equal? (command-spec-kind restored-spec) 'composition)
  (check-equal? (command-spec-payload restored-spec)
                (command-spec-payload spec))
  (check-equal? (config-env-command-spec restored "combo")
                restored-spec))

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
  (define shell-prompt-gen (λ (_ctx) "my-shell$ "))
  (define custom
    (display-profile (hash 'accent 'bright)
                     (hash 'shell shell-prompt-gen)
                     (hash 'shell 'my-keymap)
                     (hash 'custom 'custom-mode)
                     (hash 'env 'display-env)
                     (hash 'profile 'custom)))
  (define p (display-profile-overlay default-display-profile custom))
  (check-equal? (display-profile-theme-ref p 'accent) 'bright)
  (check-equal? (display-profile-theme-ref p 'error) 'default)
  (check-equal? (display-profile-prompt-ref p 'shell) shell-prompt-gen)
  (check-equal? (display-profile-prompt-ref p 'repl) #f)
  (check-equal? (display-profile-input-mode-ref p 'custom) 'custom-mode)
  ;; base untouched
  (check-equal? (display-profile-theme-ref default-display-profile 'accent)
                'default))

(test-case "shell runtime state is immutable and functionally threaded"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash) #:umask #o022))
  (define st0 (runtime-env-shell-state rt0))
  (check-equal? (shell-state-options st0) (hash))
  (check-equal? (shell-state-aliases st0) (hash))
  (check-equal? (shell-state-traps st0) (hash))
  (check-equal? (shell-state-hash-table st0) (hash))
  (check-equal? (shell-state-getopts st0) #f)
  (check-equal? (shell-state-umask st0) #o022)
  (check-equal? (shell-state-fd-table st0) (hash))
  (check-equal? (runtime-env-extra rt0) (hash))
  (define rt1 (runtime-env-with-shell-option rt0 'errexit #t))
  (check-true (shell-option-enabled? rt1 'errexit))
  (check-false (shell-option-enabled? rt0 'errexit))
  (define rt2 (runtime-env-with-alias rt1 "ll" "ls -l"))
  (check-equal? (runtime-env-alias-ref rt2 "ll") "ls -l")
  (check-false (runtime-env-alias-ref rt1 "ll"))
  (define rt3 (runtime-env-set-trap rt2 "EXIT" "echo bye"))
  (check-equal? (hash-ref (runtime-env-traps rt3) "EXIT") "echo bye")
  (check-equal? (runtime-env-traps rt2) (hash))
  (define rt4 (runtime-env-set-hash-entry rt3 "ls" "/bin/ls"))
  (check-equal? (hash-ref (runtime-env-hash-table rt4) "ls") "/bin/ls")
  (check-equal? (runtime-env-hash-table rt3) (hash))
  (define rt5 (runtime-env-with-getopts-cursor rt4 (getopts-cursor 2 1)))
  (define cursor (runtime-env-getopts-cursor rt5))
  (check-equal? (getopts-cursor-optind cursor) 2)
  (check-equal? (getopts-cursor-offset cursor) 1)
  (check-equal? (runtime-env-getopts-cursor rt4) #f)
  (define rt6 (runtime-env-with-umask rt5 #o077))
  (check-equal? (runtime-env-umask rt6) #o077)
  (check-equal? (runtime-env-umask rt5) #o022)
  (define rt7 (runtime-env-with-fd-table rt6 (hash 3 fd-closed-entry)))
  (check-equal? (runtime-env-fd-table rt7) (hash 3 fd-closed-entry))
  (check-equal? (runtime-env-fd-table rt6) (hash))
  (check-equal? (runtime-env-extra rt7) (hash)))

(test-case "shell variable lookup checks config-env.var-table first"
  (define rt (initial-runtime-env #:cwd "/runtime"
                                  #:env (hash "FROM_OS" "os"
                                              "BOTH" "os"
                                              "PWD" "/os-pwd")
                                  #:previous-cwd "/old"))
  ;; Explicit magicsh config vars win over inherited/OS and derived values.
  (define cfg0 (config-env-set-var default-config-env "BOTH" "cfg"))
  (check-equal? (shell-var-ref cfg0 rt "BOTH") "cfg")
  (define cfg1 (config-env-set-var cfg0 "PWD" "/configured"))
  (check-equal? (shell-var-ref cfg1 rt "PWD") "/configured")
  (define cfg2 (config-env-set-var cfg1 "work-path" "/configured-work"))
  (check-equal? (shell-var-ref cfg2 rt "work-path") "/configured-work")
  ;; Absent config entries fall back to runtime-derived values, then inherited.
  (check-equal? (shell-var-ref default-config-env rt "PWD") "/runtime")
  (check-equal? (shell-var-ref default-config-env rt "OLDPWD") "/old")
  (check-equal? (shell-var-ref default-config-env rt "work-path") "/runtime")
  (check-equal? (shell-var-ref default-config-env rt "FROM_OS") "os")
  ;; A config-env tombstone means "undefined in config-env": runtime-derived
  ;; builtins still resolve, while inherited OS env stays blocked.  When no
  ;; runtime-derived value exists either, the shell sees an empty placeholder.
  (define cfg3 (config-env-unset-var cfg1 "PWD"))
  (check-equal? (shell-var-ref cfg3 rt "PWD") "/runtime")
  (define rt-no-old (initial-runtime-env #:cwd "/runtime" #:env (hash)))
  (define cfg-old-unset (config-env-unset-var default-config-env "OLDPWD"))
  (check-equal? (shell-var-ref cfg-old-unset rt-no-old "OLDPWD") "")
  (define cfg4 (config-env-unset-var default-config-env "FROM_OS"))
  (check-equal? (shell-var-ref cfg4 rt "FROM_OS") "")
  ;; Truly absent variables still report #f when no fallback exists.
  (check-false (shell-var-ref default-config-env rt-no-old "NOPE")))

(test-case "command-spec docs live in meta and survive snapshot roundtrip"
  (define spec0 (make-external-spec "ls"))
  (check-false (command-spec-doc spec0))
  (define spec1 (command-spec-with-doc spec0 "List directory contents."))
  (check-equal? (command-spec-doc spec1) "List directory contents.")
  (check-false (command-spec-doc spec0))
  ;; Dedicated removal function clears docs; only strings are accepted by set.
  (define spec2 (command-spec-without-doc spec1))
  (check-false (command-spec-doc spec2))
  (check-equal? (command-spec-doc spec1) "List directory contents.")
  ;; Multi-line strings are kept verbatim; validation rejects non-strings.
  (define multi "Line one\nLine two")
  (check-equal? (command-spec-doc (command-spec-with-doc spec0 multi)) multi)
  (check-exn exn:fail? (lambda () (command-spec-with-doc spec0 '(a b))))
  (check-exn exn:fail? (lambda () (command-spec-with-doc spec0 #f)))
  (check-equal? (command-spec-doc (make-external-spec "ls" #:meta (hash 'doc "d2"))) "d2")
  (define def-spec
    (command-spec-with-doc
     (make-sh-def-spec (sh-def-source 'greet '(who) '((sh-cmd "echo" who))))
     "Greet someone.\nUsage: greet WHO"))
  (define cfg0 (config-env-set-def default-config-env 'greet def-spec))
  (define cfg1 (config-env-bind-shell-command cfg0 "greet" 'greet))
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (check-equal? (command-spec-doc (config-env-def restored 'greet))
                (command-spec-doc def-spec))
  (check-equal? (config-env-command-doc restored "greet")
                (command-spec-doc def-spec))
  (check-equal? (config-env-command-doc restored 'greet)
                (command-spec-doc def-spec)))

(test-case "env doc updates follow env values, overlays, and capture-ref bindings"
  (define base
    (config-env-bind-shell-command
     (config-env-define-sh default-config-env '(greet who)
                           '(sh-cmd "echo" who))
     "greet" 'greet))
  (define documented
    (config-env-set-command-doc base "greet" "Say hello."))
  ;; Pure: original env is unchanged.
  (check-false (config-env-command-doc base "greet"))
  (check-equal? (config-env-command-doc documented "greet") "Say hello.")
  (check-equal? (command-spec-doc (config-env-def documented 'greet)) "Say hello.")
  ;; def-ref updates the definition, so all bindings following it see the doc.
  (define cfg2 (config-env-bind-shell-command documented "greet2" 'greet))
  (check-equal? (config-env-command-doc cfg2 "greet2") "Say hello.")
  ;; capture-ref updates only the captured spec in that env.
  (define captured
    (config-env-bind-shell-command
     base
     "greet-fixed"
     (capture-ref (config-env-def base 'greet))))
  (define captured-doc
    (config-env-set-command-doc captured "greet-fixed" "Frozen docs."))
  (check-equal? (config-env-command-doc captured-doc "greet-fixed")
                "Frozen docs.")
  (check-false (config-env-command-doc captured-doc 'greet))
  (check-false (config-env-command-doc captured "greet-fixed"))
  ;; Overlay is right-biased and docs travel with the winning spec.
  (define merged (config-env-overlay documented base))
  (check-false (config-env-command-doc merged "greet"))
  (define merged2 (config-env-overlay base documented))
  (check-equal? (config-env-command-doc merged2 "greet") "Say hello.")
  ;; String target also resolves a definition when not bound yet.
  (define defined-only
    (config-env-define-sh default-config-env '(lonely x) '(sh-cmd "echo" x)))
  (check-equal? (config-env-command-doc
                 (config-env-set-command-doc defined-only "lonely" "Solo docs.")
                 'lonely)
                "Solo docs.")
  (check-false (config-env-command-doc
                (config-env-remove-command-doc
                 (config-env-set-command-doc defined-only "lonely" "Solo docs.")
                 "lonely")
                'lonely)))
