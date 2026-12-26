#lang racket

;;; Tests for cooperative signalfd trap dispatch (non-EXIT traps), child
;;; ignored-trap inheritance, wait interruption, and TUI signal classification.

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/string
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/runner.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/os/linux/process.rkt"
         "../magicsh/os/linux/signal.rkt"
         "../magicsh/app/signal-support.rkt")

(define (capture-run cfg rt rctx source)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define-values (cfg* rt* status effects)
    (run-source cfg rt rctx source #:io io #:host default-host))
  (values cfg* rt* status effects
          (get-output-string out)
          (get-output-string err)))

(define (make-test-env cwd)
  (initial-runtime-env #:cwd cwd
                       #:env (hash "PATH" "/usr/bin:/bin:/usr/local/bin"
                                   "HOME" cwd)))

(test-case "trapped signals execute actions at safe points and preserve status"
  (define tmp (path->string (make-temporary-file "magicsh-sig-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (cfg1 _rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "trap 'CAUGHT=yes; echo trap:$CAUGHT' USR1; kill -USR1 $$; echo after:$CAUGHT"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "trap:yes\nafter:yes\n")
      (check-equal? (config-env-var cfg1 "CAUGHT") "yes")

      ;; Trap action status does not replace the pre-trap $?.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "trap 'false' USR2; kill -USR2 $$; echo status:$?"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "status:0\n")

      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo caught' TERM; kill -TERM $$; echo after"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-equal? out3 "caught\nafter\n")

      ;; trap - resets to default; trap -p reflects removal.
      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo x' TERM; trap - TERM; trap -p TERM; echo done"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-equal? out4 "done\n")

      ;; Unsupported/reserved signals fail explicitly instead of storing a
      ;; trap that can never be dispatched.
      (define-values (_c5 _r5 _st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo x' WINCH; echo status:$?"))
      (check-true (string-contains? err5 "unsupported signal: WINCH"))
      (check-true (string-contains? out5 "status:1\n")))
    (λ () (delete-directory/files tmp))))

(test-case "foreground wait defers trapped signal action until job completes"
  (define tmp (path->string (make-temporary-file "magicsh-sig-fg-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (install-signal-policy!)
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (thread (λ ()
                (sleep 0.08)
                (send-signal! (current-pid) SIGUSR1)))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo trapped' USR1; sleep 0.25; echo done"))
      (check-equal? st 0)
      (check-equal? err "")
      (check-equal? out "trapped\ndone\n")
      (check-true (shell-signal-mask-ok?)))
    (λ () (delete-directory/files tmp))))

(test-case "wait builtin is interrupted by a trapped signal and runs the trap"
  (define tmp (path->string (make-temporary-file "magicsh-sig-wait-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (install-signal-policy!)
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (thread (λ ()
                (sleep 0.06)
                (send-signal! (current-pid) SIGUSR1)))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo trapped' USR1; sleep 0.25 & wait; echo wait:$?; wait"))
      (check-equal? st 0)
      (check-equal? err "")
      (check-true (string-contains? out "trapped\n"))
      (check-true (string-contains? out "wait:138\n"))
      (check-true (shell-signal-mask-ok?)))
    (λ () (delete-directory/files tmp))))


(test-case "default signal in simulated subshell aborts only the subshell"
  (define tmp (path->string (make-temporary-file "magicsh-sig-subsig-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (install-signal-policy!)
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo OUTER-EXIT' EXIT; (/bin/sh -c 'kill -USR1 $PPID'); echo sub:$?; echo outer"))
      (check-equal? st 0)
      (check-equal? err "")
      ;; Subshell abort must not run the outer EXIT trap; it runs once at the
      ;; top-level boundary.
      (check-equal? out "sub:138\nouter\nOUTER-EXIT\n"))
    (λ () (delete-directory/files tmp))))

(test-case "trap '' is inherited by external and background worker children"
  (define tmp (path->string (make-temporary-file "magicsh-sig-ignore-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "trap '' USR1; /bin/sh -c 'kill -USR1 $$; echo survived'; echo parent"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-equal? out1 "survived\nparent\n")

      ;; Background compound runs in a Racket worker process; the ignored
      ;; trap crosses via the worker payload and applies to its children.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "trap '' USR1; (sh -c 'kill -USR1 $$; echo worker-survived') & wait; echo done"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-true (string-contains? out2 "worker-survived\n"))
      (check-true (string-contains? out2 "done\n")))
    (λ () (delete-directory/files tmp))))

(test-case "subshell trap reset drops caught traps and keeps ignored traps"
  (define tmp (path->string (make-temporary-file "magicsh-sig-sub-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c _r st _f out err)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo outer' USR1; trap '' USR2; (trap -p USR1; trap -p USR2; echo sub); trap -p USR1"))
      (check-equal? st 0)
      (check-equal? err "")
      (check-true (string-contains? out "trap -- '' USR2\n"))
      (check-true (string-contains? out "sub\n"))
      (define lines (string-split out "\n" #:trim? #f))
      ;; Only the outer USR1 trap entry remains (no inner USR1 entry).
      (check-equal? (count (λ (l) (string-contains? l "'echo outer' USR1")) lines) 1))
    (λ () (delete-directory/files tmp))))

(test-case "run-trap-source skips natural EXIT trap and preserves $?"
  (define tmp (path->string (make-temporary-file "magicsh-sig-src-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (runtime-env-with-status (make-test-env tmp) 7))
      (define rctx (make-racket-context))
      (define-values (cfg1 rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "trap 'echo EXIT-RAN' EXIT; trap 'echo setup' USR1"))
      (check-equal? st1 0)
      (check-equal? out1 "EXIT-RAN\n") ; capture-run itself is a top-level run
      (check-equal? err1 "")
      (define out (open-output-string))
      (define err (open-output-string))
      (define io (io-ports (open-input-string "") out err))
      (define-values (_c2 rt2 _st2 _f2)
        (run-trap-source cfg1
                         (runtime-env-with-status rt1 7)
                         rctx
                         "echo action"
                         #:io io
                         #:host default-host))
      (check-equal? (get-output-string out) "action\n")
      (check-equal? (get-output-string err) "")
      (check-equal? (runtime-env-status rt2) 7))
    (λ () (delete-directory/files tmp))))

(test-case "TUI signal classification respects traps vs shutdown"
  (install-signal-policy!)
  (send-signal! (current-pid) SIGUSR1)
  (sleep 0.02)
  (define-values (shutdown1 chld1 actions1)
    (drain-shell-signals! #:trap-table (hash "USR1" "echo trapped")))
  (check-false shutdown1)
  (check-false chld1)
  (check-equal? actions1 '("echo trapped"))

  (send-signal! (current-pid) SIGTERM)
  (sleep 0.02)
  (define-values (shutdown2 chld2 actions2)
    (drain-shell-signals! #:trap-table (hash "TERM" "echo cleanup")))
  (check-false shutdown2)
  (check-false chld2)
  (check-equal? actions2 '("echo cleanup"))

  (send-signal! (current-pid) SIGTERM)
  (sleep 0.02)
  (define-values (shutdown3 chld3 actions3)
    (drain-shell-signals! #:trap-table (hash)))
  (check-equal? shutdown3 (+ 128 SIGTERM))
  (check-false chld3)
  (check-equal? actions3 '()))
