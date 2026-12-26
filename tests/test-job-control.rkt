#lang racket

;;; Tests for real Linux process pipelines, jobs, signals and foreground pgrp
;;; handling in the rebuild shell semantics (bypassing Racket's signal machinery).

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/string
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/runner.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/jobs/table.rkt"
         "../magicsh/os/linux/process.rkt"
         "../magicsh/os/linux/signal.rkt"
         "../magicsh/session.rkt")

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

(test-case "real process pipeline streams and closes pipes early"
  (define tmp (path->string (make-temporary-file "magicsh-jc-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_cfg _rt status _fx out err)
        (capture-run default-config-env rt0 rctx "yes | head -n 3"))
      (check-equal? status 0)
      (check-equal? err "")
      (check-equal? out "y\ny\ny\n")

      ;; external command substitution now captures through the real host
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx "echo $(/bin/echo hi)"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-equal? out2 "hi\n"))
    (λ () (delete-directory/files tmp))))

(test-case "background job lifecycle: jobs/stop/bg/kill/wait"
  (define tmp (path->string (make-temporary-file "magicsh-jc-bg-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (cfg1 rt1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx "sleep 5 &"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-true (regexp-match? #rx"\\[[0-9]+\\] [0-9]+" out1))
      ;; background job does not dirty config-env, but job-runtime lives in
      ;; runtime-env.extra
      (check-true (config-env=? cfg1 default-config-env))
      (check-true (job-runtime? (runtime-env-job-runtime rt1)))

      (define-values (_c2 rt2 st2 _f2 _o2 e2)
        (capture-run cfg1 rt1 rctx "kill -STOP %1"))
      (check-equal? st2 0)
      (check-equal? e2 "")

      (define-values (_c3 rt3 st3 _f3 out3 e3)
        (capture-run cfg1 rt2 rctx "jobs"))
      (check-equal? st3 0)
      (check-equal? e3 "")
      (check-true (regexp-match? #rx"Stopped.*sleep 5" out3))

      (define-values (_c4 rt4 st4 _f4 out4 e4)
        (capture-run cfg1 rt3 rctx "bg %1"))
      (check-equal? st4 0)
      (check-equal? e4 "")
      (check-true (regexp-match? #rx"\\[1\\] sleep 5 &" out4))

      (define-values (_c5 rt5 st5 _f5 out5 e5)
        (capture-run cfg1 rt4 rctx "jobs"))
      (check-equal? st5 0)
      (check-equal? e5 "")
      (check-true (regexp-match? #rx"Running.*sleep 5" out5))

      (define-values (_c6 rt6 st6 _f6 _o6 e6)
        (capture-run cfg1 rt5 rctx "kill %1"))
      (check-equal? st6 0)
      (check-equal? e6 "")

      (define-values (_c7 rt7 st7 _f7 _o7 e7)
        (capture-run cfg1 rt6 rctx "wait %1"))
      (check-equal? st7 143) ; SIGTERM = 15 => 128 + 15
      (check-equal? e7 "")

      (define-values (_c8 _rt8 st8 _f8 out8 e8)
        (capture-run cfg1 rt7 rctx "jobs"))
      (check-equal? st8 0)
      (check-equal? e8 "")
      (check-equal? out8 ""))
    (λ () (delete-directory/files tmp))))

(test-case "background pipeline writes file, wait joins, jobs reports Done"
  (define tmp (path->string (make-temporary-file "magicsh-jc-file-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 _r1 st1 _f1 _o1 e1)
        (capture-run default-config-env rt0 rctx
                     "sh -c 'sleep 0.05; echo done > bgfile' & wait"))
      (check-equal? st1 0)
      (check-equal? e1 "")
      (check-equal? (file->string (build-path tmp "bgfile")) "done\n")

      (define-values (_c2 rt2 st2 _f2 _o2 e2)
        (capture-run default-config-env rt0 rctx "sleep 0.05 & sleep 0.15"))
      (check-equal? st2 0)
      (check-equal? e2 "")
      (define-values (_c3 _r3 st3 _f3 out3 e3)
        (capture-run default-config-env rt2 rctx "jobs"))
      (check-equal? st3 0)
      (check-equal? e3 "")
      (check-true (regexp-match? #rx"Done.*sleep 0.05" out3)))
    (λ () (delete-directory/files tmp))))

(test-case "fg resumes a stopped job and waits for exit"
  (define tmp (path->string (make-temporary-file "magicsh-jc-fg-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (define-values (_c1 rt1 _st1 _f1 _o1 _e1)
        (capture-run default-config-env rt0 rctx "sleep 0.1 &"))
      (define-values (_c2 rt2 _st2 _f2 _o2 _e2)
        (capture-run default-config-env rt1 rctx "kill -STOP %1"))
      (define-values (_c3 rt3 _st3 _f3 out3 _e3)
        (capture-run default-config-env rt2 rctx "jobs"))
      (check-true (regexp-match? #rx"Stopped.*sleep 0.1" out3))
      (define-values (_c4 rt4 st4 _f4 out4 e4)
        (capture-run default-config-env rt3 rctx "fg %1"))
      (check-equal? st4 0)
      (check-equal? e4 "")
      (check-true (regexp-match? #rx"\\[1\\] sleep 0.1" out4))
      (define-values (_c5 _rt5 _st5 _f5 out5 _e5)
        (capture-run default-config-env rt4 rctx "jobs"))
      (check-equal? out5 ""))
    (λ () (delete-directory/files tmp))))

(test-case "SIGINT to shell is forwarded to foreground job group"
  (define tmp (path->string (make-temporary-file "magicsh-jc-sig-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (install-signal-policy!)
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))
      (thread (λ ()
                (sleep 0.6)
                (send-signal! (current-pid) SIGINT)))
      (define-values (_cfg _rt status _fx out err)
        (capture-run default-config-env rt0 rctx
                     "sh -c 'trap \"echo caught; exit 7\" INT; sleep 5'"))
      (check-equal? status 7)
      (check-equal? err "")
      (check-equal? out "caught\n"))
    (λ () (delete-directory/files tmp))))

(test-case "session hup terminates live jobs"
  (define tmp (path->string (make-temporary-file "magicsh-jc-hup-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define out (open-output-string))
      (define err (open-output-string))
      (define io (io-ports (open-input-string "") out err))
      (define sess0
        (make-session #:io io
                      #:host default-host
                      #:runtime-env (make-test-env tmp)))
      (define-values (sess1 st1 _fx1)
        (session-run-source sess0 "sleep 5 &"))
      (check-equal? st1 0)
      (session-hup-jobs! sess1)
      (define-values (_sess2 st2 _fx2)
        (session-run-source sess1 "wait %1"))
      (check-equal? st2 129) ; SIGHUP = 1 => 128 + 1
      (check-equal? (get-output-string err) ""))
    (λ () (delete-directory/files tmp))))

(test-case "wait accepts PIDs and jobs; jobs -l/-p report leaders"
  (define tmp (path->string (make-temporary-file "magicsh-jc-waitpid-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      ;; wait PID (the common `p=$!; wait $p` pattern).
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "sleep 0.05 & p=$!; wait $p; echo rc=$?"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-true (regexp-match? #rx"rc=0" out1))

      ;; wait with no operands waits for all children and returns 0.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "sh -c 'exit 5' & wait; echo rc=$?"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-true (string-contains? out2 "rc=0"))

      ;; jobs -p prints only the leader pid; -l includes status and pid.
      (define-values (c3 r3 _st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx "sleep 0.2 &"))
      (check-equal? err3 "")
      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run c3 r3 rctx "jobs -p"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-true (regexp-match? #px"^[0-9]+\n$" out4))
      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run c3 r3 rctx "jobs -l; kill %1; wait %1"))
      (check-equal? st5 143)
      (check-equal? err5 "")
      (check-true (regexp-match? #rx"\\[1\\] .* [0-9]+ Running +sleep 0\\.2" out5)))
    (λ () (delete-directory/files tmp))))

(test-case "shell worker runs compound, function, and-or, and redirection background jobs"
  (define tmp (path->string (make-temporary-file "magicsh-jc-worker-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define rt0 (make-test-env tmp))
      (define rctx (make-racket-context))

      ;; Compound/group background is a real async worker job, not inline.
      (define-values (_c1 _r1 st1 _f1 out1 err1)
        (capture-run default-config-env rt0 rctx
                     "(sleep 0.05; echo inner) & wait; echo rc=$?"))
      (check-equal? st1 0)
      (check-equal? err1 "")
      (check-true (string-contains? out1 "inner\n"))
      (check-true (string-contains? out1 "rc=0\n"))

      ;; Shell functions and unexported config vars cross into the worker.
      (define-values (_c2 _r2 st2 _f2 out2 err2)
        (capture-run default-config-env rt0 rctx
                     "x=val; f() { echo F:$x:$1; }; f arg & wait; echo rc=$?"))
      (check-equal? st2 0)
      (check-equal? err2 "")
      (check-true (string-contains? out2 "F:val:arg\n"))
      (check-true (string-contains? out2 "rc=0\n"))

      ;; POSIX background AND-OR list runs as one worker job.
      (define-values (_c3 _r3 st3 _f3 out3 err3)
        (capture-run default-config-env rt0 rctx
                     "false && echo no || echo yes & wait; echo rc=$?"))
      (check-equal? st3 0)
      (check-equal? err3 "")
      (check-true (string-contains? out3 "yes\n"))
      (check-true (string-contains? out3 "rc=0\n"))

      ;; Redirections inside the worker resolve against the runtime cwd.
      (define-values (_c4 _r4 st4 _f4 out4 err4)
        (capture-run default-config-env rt0 rctx
                     "(echo hi > worker-out.txt) & wait; cat worker-out.txt"))
      (check-equal? st4 0)
      (check-equal? err4 "")
      (check-true (string-suffix? out4 "\nhi\n"))

      ;; Persistent shell fds are inherited across the worker boundary.
      (define-values (_c5 _r5 st5 _f5 out5 err5)
        (capture-run default-config-env rt0 rctx
                     "exec 3>worker-fd.txt; { echo fd >&3; } & wait; cat worker-fd.txt"))
      (check-equal? st5 0)
      (check-equal? err5 "")
      (check-true (string-contains? out5 "fd\n"))

      ;; kill %job signals the worker pgroup and wait reports the status.
      (define-values (_c6 _r6 st6 _f6 out6 err6)
        (capture-run default-config-env rt0 rctx
                     "(sleep 5) & kill %1; wait %1; echo rc=$?"))
      (check-equal? st6 0)
      (check-equal? err6 "")
      (check-true (string-contains? out6 "rc=143\n")))
    (λ () (delete-directory/files tmp))))
