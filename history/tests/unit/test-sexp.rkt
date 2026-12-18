#lang racket

;;; Unit tests for the s-expression shell operations API / job control.

(require rackunit
         racket/file
         racket/port
         "../../magicsh/shell/sexp/api.rkt"
         "../../magicsh/shell/io.rkt"
         "../../magicsh/shell/jobs/table.rkt"
         "../../magicsh/shell/jobs/select.rkt"
         "../../magicsh/shell/jobs/reap.rkt"
         "../../magicsh/shell/jobs/operations.rkt"
         "../../magicsh/shell/command.rkt"
         "../../magicsh/shell/registry.rkt"
         "../../magicsh/shell/control.rkt"
         "../../magicsh/shell/state.rkt"
         "../../magicsh/shell/env.rkt"
         "../../magicsh/shell/signals.rkt"
         "../../magicsh/os/linux/process.rkt"
         "../../magicsh/os/linux/signal.rkt")

(define (capture run-thunk)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define result (run-thunk io))
  (values result (get-output-string out) (get-output-string err)))

(test-case "first-class shell computations and status helpers"
  (define c (sh-cmd "echo" "hi" 42))
  (check-true (sh-comp? c))
  (check-true (sh-spec? c))
  (define r (sh-redirect c 1 'out "out.txt"))
  (check-true (sh-comp? r))
  (check-true (sh-comp? (sh-pipe c c)))
  (check-true (sh-comp? (sh-and c c)))
  (check-true (sh-comp? (sh-or c c)))
  (check-true (sh-comp? (sh-seq c c)))
  (check-true (sh-comp? (sh-not c)))
  (check-true (sh-comp? (sh-subshell c)))
  (check-equal? (sh-status->exit-code (sh-status 'ok 0)) 0)
  (check-equal? (sh-status->exit-code (sh-status 'failed 3)) 3)
  (check-equal? (sh-status->exit-code (sh-status 'killed 9)) 137)
  (check-true (sh-ok? (sh-status 'ok 0)))
  (check-true (sh-stopped? (sh-status 'stopped 20))))

(test-case "sh-bind is explicit computation sugar"
  (define comp
    (sh-bind (sh-cmd "echo" "a")
             (λ (status)
               (if (zero? status)
                   (sh-cmd "echo" "b")
                   (sh-cmd "echo" "fail")))))
  (check-true (sh-comp? comp))
  (check-equal? (sh-run/string comp #:runtime (make-shell-runtime))
                "a\nb\n"))

(test-case "Racket control flow over computations and shell transform"
  (define conditional
    (sh-bind (sh-cmd "test" "1" "=" "2")
             (λ (status)
               (if (zero? status)
                   (sh-cmd "echo" "yes")
                   (sh-cmd "echo" "no")))))
  (check-equal? (sh-run/string conditional #:runtime (make-shell-runtime))
                "no\n")
  ;; shell syntax compiles to the same first-class computation layer
  (define compiled
    (source->computation
     "if false; then echo no; else echo yes; fi"))
  (check-true (sh-comp? compiled))
  (check-equal? (sh-run/string compiled #:runtime (make-shell-runtime))
                "yes\n"))

(test-case "sh-run: pipe, and/or, seq, redirect"
  (define tmp-pipe (path->string (make-temporary-file "magicsh-sexp-pipe-~a")))
  (delete-file tmp-pipe)
  (define-values (status out err)
    (capture
     (λ (io)
       (sh-run (sh-pipe (sh-cmd "echo" "hello")
                        (sh-redirect (sh-cmd "tr" "a-z" "A-Z")
                                     1 'out tmp-pipe))
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? status))
  (check-equal? (file->string tmp-pipe) "HELLO\n")
  (delete-file tmp-pipe)

  (define-values (s2 o2 e2)
    (capture
     (λ (io)
       (sh-run (sh-or (sh-cmd "false") (sh-cmd "echo" "fallback"))
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? s2))
  (check-equal? o2 "fallback\n")

  (define-values (s3 o3 e3)
    (capture
     (λ (io)
       (sh-run (sh-and (sh-cmd "false") (sh-cmd "echo" "no"))
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-failed? s3))
  (check-equal? o3 "")

  (define-values (s4 o4 e4)
    (capture
     (λ (io)
       (sh-run (sh-seq (sh-cmd "echo" "a") (sh-cmd "echo" "b"))
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? s4))
  (check-equal? o4 "a\nb\n")

  (define tmp (path->string (make-temporary-file "magicsh-sexp-~a")))
  (delete-file tmp)
  (define-values (s5 o5 e5)
    (capture
     (λ (io)
       (sh-run (sh-redirect (sh-cmd "echo" "written") 1 'out tmp)
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? s5))
  (check-equal? (file->string tmp) "written\n")
  (delete-file tmp))

(test-case "sh-start / sh-job-status / sh-wait"
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define out (open-output-string))
    (define io (io-ports (open-input-string "") out (open-output-string)))
    (define j (sh-start (sh-cmd "sleep" "0.15") #:io io))
    (check-true (job? j))
    (check-equal? (sh-job-id j) 1)
    (check-true (sh-running? (sh-job-status j)))
    (check-true (job? (sh-job 1)))
    (check-equal? (sh-job-pgid j) (sh-job-pid j))
    (define st (sh-wait j))
    (check-true (sh-ok? st))
    (check-equal? (sh-jobs) '())))

(test-case "sh-spec status: kill/stop/bg/fg/wait"
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define out (open-output-string))
    (define io (io-ports (open-input-string "") out (open-output-string)))
    (define j (sh-start (sh-cmd "sleep" "5") #:io io))
    (define st-stop (sh-kill j 'STOP))
    (sleep 0.03)
    (define st-after-stop (sh-job-status j))
    (check-true (sh-stopped? st-after-stop))
    (define st-bg (sh-bg j))
    (check-true (sh-running? st-bg))
    (sh-kill j 'KILL)
    (sleep 0.05)
    (define st-kill (sh-wait j))
    (check-true (sh-killed? st-kill))
    ;; fg resumes a background job in foreground and waits for completion
    (define j2 (sh-start (sh-cmd "sleep" "0.05") #:io io))
    (define st-fg (sh-fg j2))
    (check-true (sh-ok? st-fg))
    (check-equal? (sh-job j2) #f)))

(test-case "job-level redirection and output capture"
  ;; redirect entire seq: first leaf truncates, later leaves append
  (define tmp (path->string (make-temporary-file "magicsh-sexp-redir-~a")))
  (delete-file tmp)
  (define-values (st out err)
    (capture
     (λ (io)
       (sh-run (sh-redirect
                (sh-seq (sh-cmd "echo" "a") (sh-cmd "echo" "b"))
                1 'out tmp)
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? st))
  (check-equal? (file->string tmp) "a\nb\n")
  (delete-file tmp)

  ;; pipe redirect: stdout of last stage to file
  (define tmp2 (path->string (make-temporary-file "magicsh-sexp-pipe-redir-~a")))
  (delete-file tmp2)
  (define-values (st2 _out2 _err2)
    (capture
     (λ (io)
       (sh-run (sh-redirect
                (sh-pipe (sh-cmd "echo" "hello")
                         (sh-cmd "tr" "a-z" "A-Z"))
                1 'out tmp2)
               #:io io #:runtime (make-shell-runtime)))))
  (check-true (sh-ok? st2))
  (check-equal? (file->string tmp2) "HELLO\n")
  (delete-file tmp2)

  ;; sh-run/string captures builtin and external output
  (define s
    (sh-run/string (sh-pipe (sh-cmd "echo" "hello")
                            (sh-cmd "tr" "a-z" "A-Z"))
                   #:runtime (make-shell-runtime)))
  (check-equal? s "HELLO\n")
  (define b
    (sh-run/bytevector (sh-cmd "echo" "bytes")
                       #:runtime (make-shell-runtime)))
  (check-equal? b #"bytes\n")
  (define seq-out
    (sh-run/string (sh-seq (sh-cmd "echo" "a") (sh-cmd "echo" "b"))
                   #:runtime (make-shell-runtime)))
  (check-equal? seq-out "a\nb\n"))

(test-case "exit HUP cleanup signals live jobs"
  (parameterize ([current-shell-runtime (make-shell-runtime)])
    (define io (io-ports (open-input-string "") (open-output-string) (open-output-string)))
    (define j (sh-start (sh-cmd "sleep" "5") #:io io))
    (runtime-hup-all-jobs! (current-shell-runtime))
    (sleep 0.08)
    (define st (sh-wait j))
    (check-true (sh-killed? st))
    (check-equal? (sh-status-value st) SIGHUP)))
