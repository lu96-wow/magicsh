#lang racket

;;; Unit tests for the rebuild execution boundary and environment invariants.

(require rackunit
         racket/file
         racket/port
         racket/string
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/env/effective.rkt"
         "../magicsh/env/fd.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/effect.rkt"
         "../magicsh/exec/runner.rkt"
         "../magicsh/exec/context.rkt"
         "../magicsh/exec/api.rkt"
         "../magicsh/docs/command-docs.rkt")

(define (capture-run cfg rt rctx source #:host [host #f])
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (cfg* rt* status effects)
    (if host
        (run-source cfg rt rctx source #:io io #:host host)
        (run-source cfg rt rctx source #:io io
                    #:host (make-host
                            (λ (argv _env _cwd io)
                              (io-write-err io
                                            (format "~a: command not found\n"
                                                    (car argv)))
                              127)))))
  (values cfg* rt* status effects
          (get-output-string out)
          (get-output-string err)))

(define (recording-host calls-box)
  (make-host
   (λ (argv env cwd io)
     (set-box! calls-box
               (cons (list argv env cwd) (unbox calls-box)))
     (io-write io (format "<spawn ~a>\n" (car argv)))
     0)))

(test-case "observation command does not dirty config or runtime"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define calls (box '()))
  (define-values (cfg1 rt1 status effects out err)
    (capture-run cfg0 rt0 rctx "ls -l" #:host (recording-host calls)))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? out "<spawn ls>\n")
  (check-true (eq? cfg1 cfg0))
  (check-equal? (config-env-digest cfg1) (config-env-digest cfg0))
  (check-equal? (runtime-env-cwd rt1) "/tmp")
  (check-true (eq? rt1 rt0))
  (define call (car (unbox calls)))
  (check-equal? (car call) '("ls" "-l"))
  (check-equal? (hash-ref (cadr call) "PATH") "/bin")
  (check-equal? (caddr call) "/tmp")
  (check-true (ormap (λ (e) (eq? (effect-kind e) 'process/spawn)) effects)))

(test-case "cd changes runtime only and never process cwd"
  (define tmp (path->string (make-temporary-file "magicsh-rebuild-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define cfg0 default-config-env)
      (define rt0 (initial-runtime-env #:cwd "/tmp"
                                       #:env (hash "PATH" "/bin")))
      (define rctx (make-racket-context))
      (define process-cwd-before (current-directory))
      (define-values (cfg1 rt1 status _effects _out err)
        (capture-run cfg0 rt0 rctx (format "cd ~a" tmp)))
      (check-equal? status 0)
      (check-equal? err "")
      (check-true (eq? cfg1 cfg0))
      (check-equal? (runtime-env-cwd rt0) "/tmp")
      (check-equal? (runtime-env-cwd rt1) tmp)
      (check-equal? (runtime-env-previous-cwd rt1) "/tmp")
      (check-equal? (current-directory) process-cwd-before)
      ;; pwd observes runtime-env cwd, not Racket's process cwd
      (define-values (_cfg2 _rt2 st2 _fx2 out2 _err2)
        (capture-run cfg1 rt1 rctx "pwd"))
      (check-equal? st2 0)
      (check-equal? out2 (string-append tmp "\n")))
    (λ () (delete-directory/files tmp))))

(test-case "export/unset change config-env, not runtime-env"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define-values (cfg1 rt1 status _effects _out err)
    (capture-run cfg0 rt0 rctx "export FOO=bar"))
  (check-equal? status 0)
  (check-equal? err "")
  (check-true (eq? rt1 rt0))
  (check-equal? (config-env-var cfg1 "FOO") "bar")
  (check-true (config-env-exported? cfg1 "FOO"))
  (check-equal? (hash-ref (effective-process-env cfg1 rt1) "FOO") "bar")
  (define diff (config-env-diff cfg0 cfg1))
  (check-equal? (config-diff-added-vars diff) '("FOO"))
  (check-equal? (config-diff-exports-changed diff) '("FOO"))

  (define-values (cfg2 rt2 status2 _effects2 _out2 _err2)
    (capture-run cfg1 rt1 rctx "unset FOO"))
  (check-equal? status2 0)
  (check-true (eq? rt2 rt1))
  (check-false (config-env-has-var? cfg2 "FOO"))
  (check-false (config-env-exported? cfg2 "FOO"))
  (check-false (hash-ref (effective-process-env cfg2 rt2) "FOO" #f)))

(test-case "define-sh then bind-shell-command are separate config steps"
  (define cfg0 default-config-env)
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define cfg1
    (config-env-define-sh cfg0 '(greet who)
                          '(sh-cmd "echo" who)))
  ;; shell binding does not exist yet
  (define-values (_c _r status0 _fx out0 err0)
    (capture-run cfg1 rt0 rctx "greet-who world"))
  (check-equal? status0 127)
  (check-equal? out0 "")
  (check-true (regexp-match? #rx"command not found" err0))

  (define cfg2 (config-env-bind-shell-command cfg1 "greet-who" 'greet))
  (define-values (cfg3 rt3 status1 _fx1 out1 err1)
    (capture-run cfg2 rt0 rctx "greet-who world"))
  (check-equal? status1 0)
  (check-equal? err1 "")
  (check-equal? out1 "world\n")
  (check-true (eq? cfg3 cfg2))
  (check-true (eq? rt3 rt0))

  (define diff (config-env-diff default-config-env cfg2))
  (check-equal? (config-diff-added-defs diff) '(greet))
  (check-equal? (config-diff-added-bindings diff) '("greet-who")))

(test-case "sh-def bodies sequence multiple forms"
  (define cfg0
    (config-env-define-sh default-config-env '(hi who)
                          '(sh-cmd "echo" "hello")
                          '(sh-cmd "echo" who)))
  (define cfg1 (config-env-bind-shell-command cfg0 "hi" 'hi))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status _fx out err)
    (capture-run cfg1 rt0 rctx "hi there"))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? out "hello\nthere\n"))

(test-case "missing definition is reported, never falls through"
  (define cfg-removed
    (config-env-remove-def default-config-env 'echo))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status _fx out err)
    (capture-run cfg-removed rt0 rctx "echo hi"))
  (check-equal? status 127)
  (check-equal? out "")
  (check-true (regexp-match? #rx"missing definition" err)))

(test-case "first-class computations and combinators run over explicit context"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define comp
    (sh-seq (sh-cmd "echo" "a")
            (sh-and (sh-cmd "true") (sh-cmd "echo" "b"))
            (sh-or (sh-cmd "false") (sh-cmd "echo" "c"))))
  (define-values (cfg1 rt1 status _fx out err)
    (capture-run default-config-env rt0 rctx comp))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? out "a\nb\nc\n")
  (check-true (eq? cfg1 default-config-env))
  (check-equal? rt1 rt0))

(test-case "snapshot restore does not override runtime cwd"
  (define cfg0 (config-env-set-exported-var default-config-env "A" "1"))
  (define snap (config-env-snapshot cfg0))
  (define restored (config-env-from-snapshot snap))
  (define rt0 (initial-runtime-env #:cwd "/elsewhere" #:env (hash)))
  (define rctx (make-racket-context))
  (define process-cwd-before (current-directory))
  (define-values (_cfg _rt status _fx out _err)
    (capture-run restored rt0 rctx "pwd"))
  (check-equal? status 0)
  (check-equal? out "/elsewhere\n")
  (check-equal? (current-directory) process-cwd-before))

(test-case "subshell discards config/runtime changes but keeps status"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash "HOME" "/tmp")))
  (define rctx (make-racket-context))
  (define comp
    (comp-subshell
     (sh-seq (sh-cmd "export" "TMP=1")
             (sh-cmd "false"))))
  (define-values (cfg1 rt1 status _fx _out _err)
    (capture-run default-config-env rt0 rctx comp))
  (check-equal? status 1)
  (check-true (eq? cfg1 default-config-env))
  (check-equal? (runtime-env-cwd rt1) (runtime-env-cwd rt0))
  (check-equal? (runtime-env-status rt1) 1)
  (check-equal? (runtime-env-status rt0) 0))

(test-case "sh-def body can reference Racket-side functions"
  (define cfg0
    (config-env-define-sh default-config-env '(greet who)
                          '(sh-cmd "echo" (format "hello ~a" who))))
  (define cfg1 (config-env-bind-shell-command cfg0 "greet-who" 'greet))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status _fx out err)
    (capture-run cfg1 rt0 rctx "greet-who world"))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? out "hello world\n"))

(test-case "default host spawns external command with derived env/cwd"
  (define tmp (path->string (make-temporary-file "magicsh-host-~a" 'directory)))
  (define out-file (make-temporary-file "magicsh-host-out-~a"))
  (dynamic-wind
    void
    (λ ()
      (with-output-to-file (build-path tmp "marker.txt")
        (λ () (display "ok")))
      (define out-port (open-output-file out-file #:exists 'truncate/replace))
      (define io (io-ports (open-input-string "") out-port out-port))
      (define cfg0 default-config-env)
      (define rt0 (initial-runtime-env
                   #:cwd tmp
                   #:env (hash "PATH" "/usr/bin:/bin")))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx)
        (run-source cfg0 rt0 rctx "ls" #:io io #:host default-host))
      (close-output-port out-port)
      (check-equal? status 0)
      (define output (file->string out-file))
      (check-true (regexp-match? #rx"marker[.]txt" output)))
    (λ ()
      (with-handlers ([exn? void]) (delete-file out-file))
      (with-handlers ([exn? void]) (delete-directory/files tmp)))))

(test-case "alias command-spec resolves target through config-env"
  (define cfg0
    (config-env-set-def default-config-env 'myls
                        (make-alias-spec "myls" 'ls)))
  (define cfg1 (config-env-bind-shell-command cfg0 "myls" 'myls))
  (define rt0 (initial-runtime-env #:cwd "/tmp"
                                   #:env (hash "PATH" "/bin")))
  (define rctx (make-racket-context))
  (define calls (box '()))
  (define-values (cfg2 rt2 status _fx out _err)
    (capture-run cfg1 rt0 rctx "myls -l" #:host (recording-host calls)))
  (check-equal? status 0)
  (check-equal? out "<spawn ls>\n")
  (check-equal? (car (car (unbox calls))) '("ls" "-l"))
  (check-true (eq? cfg2 cfg1))
  (check-true (eq? rt2 rt0)))

(test-case "alias to missing definition reports 127"
  (define cfg0
    (config-env-set-def (config-env-remove-def default-config-env 'ls)
                        'myls
                        (make-alias-spec "myls" 'ls)))
  (define cfg1 (config-env-bind-shell-command cfg0 "myls" 'myls))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status _fx out err)
    (capture-run cfg1 rt0 rctx "myls"))
  (check-equal? status 127)
  (check-equal? out "")
  (check-true (regexp-match? #rx"alias target is missing" err)))

(test-case "sh-pipe connects computations and threads last status"
  (define (write-comp text)
    (make-comp
     (λ (ctx)
       (io-write (sh-ctx-io ctx) text)
       (io-write-err (sh-ctx-io ctx) "pipe-warn\n")
       (values ctx 0))
     text))
  (define (upper-comp status)
    (make-comp
     (λ (ctx)
       (define i (sh-ctx-io ctx))
       (define out (open-output-bytes))
       (let loop ()
         (define b (io-read i))
         (unless (eof-object? b)
           (write-bytes b out)
           (loop)))
       (io-write (sh-ctx-io ctx)
                 (string-upcase (bytes->string/utf-8 (get-output-bytes out))))
       (values ctx status))
     "upper"))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define comp (sh-pipe (write-comp "hello\n") (upper-comp 7)))
  (define-values (cfg* rt* status _fx out err)
    (capture-run default-config-env rt0 rctx comp))
  (check-equal? status 7)
  (check-equal? (runtime-env-status rt*) 7)
  (check-equal? out "HELLO\n")
  (check-equal? err "pipe-warn\n")
  (check-true (eq? cfg* default-config-env))
  ;; single stage pipe is the identity computation
  (define single (write-comp "x"))
  (check-true (eq? (sh-pipe single) single))
  (check-exn exn:fail? (λ () (sh-pipe))))

(test-case "composition command-spec runs serializable computation description"
  (define spec
    (make-composition-spec
     "greet2"
     '(sh-seq (sh-cmd "echo" "one") (sh-cmd "echo" "two"))))
  (define cfg0 (config-env-set-def default-config-env 'greet2 spec))
  (define cfg1 (config-env-bind-shell-command cfg0 "greet2" 'greet2))
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (cfg2 rt2 status _fx out err)
    (capture-run cfg1 rt0 rctx "greet2"))
  (check-equal? status 0)
  (check-equal? err "")
  (check-equal? out "one\ntwo\n")
  (check-true (eq? cfg2 cfg1))
  (check-true (eq? rt2 rt0))

  ;; Arguments are rejected explicitly (fixed composition takes no argv).
  (define-values (_cfg3 _rt3 status3 _fx3 _out3 err3)
    (capture-run cfg1 rt0 rctx "greet2 extra"))
  (check-equal? status3 2)
  (check-true (regexp-match? #rx"expected no arguments" err3))

  ;; String payload is accepted as shell source shorthand.
  (define spec-src (make-composition-spec "shout" "echo hi"))
  (define cfg-src
    (config-env-bind-shell-command
     (config-env-set-def default-config-env 'shout spec-src)
     "shout" 'shout))
  (define-values (_c4 _r4 st4 _fx4 out4 err4)
    (capture-run cfg-src rt0 rctx "shout"))
  (check-equal? st4 0)
  (check-equal? err4 "")
  (check-equal? out4 "hi\n")

  ;; Snapshot roundtrip keeps the description, and a fresh racket-context can
  ;; compile and run it (no closure stored in config-env).
  (define restored (config-env-from-snapshot (config-env-snapshot cfg1)))
  (define-values (_c5 _r5 st5 _fx5 out5 err5)
    (capture-run restored rt0 (make-racket-context) "greet2"))
  (check-equal? st5 0)
  (check-equal? err5 "")
  (check-equal? out5 "one\ntwo\n"))

(test-case "composition local docs describe payload"
  (define spec
    (make-composition-spec "combo" '(sh-seq (sh-cmd "echo" "x"))))
  (define lines (command-spec-local-lines spec))
  (check-true (pair? lines))
  (check-true (string-contains? (string-join lines "\n") "composition"))
  (check-true (string-contains? (string-join lines "\n") "sh-seq")))

(test-case "explicit shell exit is recorded as a shell/exit effect"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status effects _out err)
    (capture-run default-config-env rt0 rctx "exit 7"))
  (check-equal? status 7)
  (check-equal? err "")
  (check-equal? (effects-shell-exit-code effects) 7)
  ;; Ordinary command status 1 must not be mistaken for shell exit.
  (define-values (_cfg2 _rt2 status2 effects2 _out2 _err2)
    (capture-run default-config-env rt0 rctx "false"))
  (check-equal? status2 1)
  (check-false (effects-shell-exit-code effects2)))

(test-case "effects are returned in chronological order"
  (define rt0 (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define-values (_cfg _rt status effects out _err)
    (capture-run default-config-env rt0 rctx "echo one; export X=1; echo two"))
  (check-equal? status 0)
  (check-equal? out "one\ntwo\n")
  (define kinds (map effect-kind effects))
  (check-equal? (take kinds 4)
                '(command/invoke io/write command/invoke config/export))
  (check-true (>= (length kinds) 6)))


(test-case "exec replaces host process via host capability"
  (define cfg0 (config-env-set-var default-config-env "BASE" "v"))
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
     (λ (argv env cwd)
       (set-box! called (list argv env cwd))
       (raise 'exec-replaced))))
  (define caught
    (with-handlers ([(λ (e) (eq? e 'exec-replaced)) (λ (_e) #t)])
      (run-source cfg0 rt0 rctx "BASE=override exec mycmd arg1"
                  #:io io #:host host)
      #f))
  (check-true caught)
  (define call (unbox called))
  (check-equal? (car call) '("mycmd" "arg1"))
  (check-equal? (hash-ref (cadr call) "BASE") "override")
  (check-equal? (caddr call) "/tmp"))
