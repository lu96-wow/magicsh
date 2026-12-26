#lang racket

;;; magicsh/exec/worker-job.rkt
;;;
;;; Parent-side launch of a background shell worker process.  The worker is a
;;; real OS process spawned through the host process-ops backend with its own
;;; pgroup.  Its lifecycle is a normal job in the shell job table: wait/kill/
;;; jobs/fg/bg/HUP all operate on the worker pid/pgid.

(require racket/list
         racket/path
         racket/runtime-path
         racket/string
         "../ast/model.rkt"
         "../ast/io.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/snapshot.rkt"
         "../env/effective.rkt"
         "../env/process-env.rkt"
         "../env/fd.rkt"
         "../jobs/table.rkt"
         "../os/process-ops.rkt"
         "../os/linux/fd.rkt"
         "../syntax/display.rkt"
         "context.rkt"
         "effect.rkt"
         "fd-utils.rkt"
         "host.rkt"
         "io.rkt"
         "subshell.rkt"
         "worker-protocol.rkt")

(provide run-background-worker-line!)

(define-runtime-path worker-main-path "worker-main.rkt")

(define (racket-exe-path)
  (define p (or (find-executable-path "racket")
                (find-system-path 'exec-file)))
  (unless p (error 'worker-job "cannot find racket executable"))
  (define s (if (path? p) (path->string p) (format "~a" p)))
  (define abs (if (absolute-path? s) s (path->string (path->complete-path s))))
  (if (file-exists? abs)
      abs
      (error 'worker-job "racket executable does not exist: ~a" abs)))

(define (worker-main-file)
  (define p (path->complete-path worker-main-path))
  (unless (file-exists? p)
    (error 'worker-job "worker entry point does not exist: ~a" (path->string p)))
  (path->string p))

(define (stripped-background-line cl)
  (command-line (command-line-items cl) #f))

(define (run-background-worker-line! cl ctx)
  (define who 'run-background-worker-line!)
  (define top-io (sh-ctx-io ctx))
  (define ops (host-process-ops (sh-ctx-host ctx)))
  (unless (process-ops? ops)
    (error who "host has no OS process backend"))
  (define cl* (stripped-background-line cl))
  (define description (command-line->display cl*))
  (define base-rt (reset-subshell-traps (sh-ctx-runtime ctx)))
  (define cfg (sh-ctx-config ctx))
  (define shell-fds
    (merge-fd-tables (runtime-env-fd-table base-rt) (io-fds top-io)))
  (define fd-specs (fd-table->worker-specs shell-fds))
  (define lines-n (ast->sexpr (list cl*)))
  (define config-n (config-env->sexpr cfg))
  (define runtime-n (runtime-env->worker-sexpr base-rt fd-specs))
  (define payload (worker-payload->sexpr lines-n config-n runtime-n))
  (define spec-fd (add1 (apply max 2 (hash-keys shell-fds))))
  (define close-fd! (process-ops-close-fd! ops))
  (define pipe! (process-ops-pipe! ops))
  (define spawn! (process-ops-spawn-process! ops))
  (define new-fa! (process-ops-new-file-actions! ops))
  (define destroy-fa! (process-ops-destroy-file-actions! ops))
  (define fa-adddup2! (process-ops-fa-adddup2! ops))
  (define fa-addopen! (process-ops-fa-addopen! ops))
  (define fa-addchdir! (process-ops-fa-addchdir! ops))
  (define fd->port (process-ops-fd->port ops))

  (define spec-r #f)
  (define spec-w #f)
  (define out-r #f)
  (define out-w #f)
  (define err-r #f)
  (define err-w #f)
  (define temp-fds '())
  (define fa #f)
  (define (close-all-fds!)
    (for ([fd (in-list (list spec-r spec-w out-r out-w err-r err-w))])
      (when (and fd (>= fd 0)) (close-fd! fd)))
    (for ([fd (in-list temp-fds)])
      (when (and fd (>= fd 0)) (close-fd! fd)))
    (when fa (destroy-fa! fa)))

  (with-handlers
      ([exn:fail?
        (λ (e)
          (close-all-fds!)
          (define msg (format "magicsh: cannot run background job: ~a\n"
                              (exn-message e)))
          (io-write-err top-io msg)
          (define ctx* (sh-ctx-with-status ctx 2))
          (values ctx* 2))])
    (define terminal? (io-terminal? top-io))
    (define-values (spec-r* spec-w*) (pipe!))
    (set! spec-r spec-r*)
    (set! spec-w spec-w*)
    (unless terminal?
      (define-values (or* ow*) (pipe!))
      (set! out-r or*)
      (set! out-w ow*)
      (define-values (er* ew*) (pipe!))
      (set! err-r er*)
      (set! err-w ew*))
    (define-values (temp-map temp-fds*)
      (snapshot-fd-table-sources shell-fds))
    (set! temp-fds temp-fds*)
    (set! fa (new-fa!))
    (fa-addchdir! fa (runtime-env-cwd base-rt))
    ;; Background jobs get /dev/null as their initial stdin; explicit shell
    ;; redirections inside the worker still apply normally.
    (fa-addopen! fa 0 "/dev/null" O_RDONLY 0)
    (unless terminal?
      (fa-adddup2! fa out-w 1)
      (fa-adddup2! fa err-w 2))
    (add-fd-table-actions! ops fa shell-fds temp-map)
    (fa-adddup2! fa spec-r spec-fd)

    (define racket-exe (racket-exe-path))
    (define worker-main (worker-main-file))
    (define argv
      (list racket-exe worker-main
            "--spec-fd" (number->string spec-fd)))
    ;; The worker is a Racket runtime process: it needs the host process
    ;; environment for module/package lookup (PLTCOLLECTS/HOME/...).  Shell
    ;; command environments come from the serialized config/runtime instead.
    (define env (process-environment-hash))
    (define envp
      (append
       (for/list ([(name value) (in-hash env)])
         (string-append name "=" (if (string? value) value (format "~a" value))))
       (list #f)))
    (define worker-pid
      (call-with-process-umask
       (runtime-env-umask base-rt)
       (λ ()
         (spawn! racket-exe
                 (append argv (list #f))
                 envp
                 fa
                 0))))
    ;; Parent side of child-owned fds can be closed immediately.
    (destroy-fa! fa)
    (set! fa #f)
    (for ([fd (in-list temp-fds)])
      (when (and fd (>= fd 0)) (close-fd! fd)))
    (set! temp-fds '())
    (close-fd! spec-r)
    (set! spec-r #f)
    (when out-w (close-fd! out-w) (set! out-w #f))
    (when err-w (close-fd! err-w) (set! err-w #f))

    ;; Send the serialized job request on the dedicated control pipe.
    (define spec-port (fd->port spec-w '(write)))
    (write payload spec-port)
    (newline spec-port)
    (flush-output spec-port)
    (close-output-port spec-port)
    (close-fd! spec-w)
    (set! spec-w #f)

    (unless terminal?
      (pump-fd-to-io ops out-r (λ (b) (io-write top-io b)))
      (set! out-r #f)
      (pump-fd-to-io ops err-r (λ (b) (io-write-err top-io b)))
      (set! err-r #f))

    (define-values (jr rt*) (runtime-env-ensure-job-runtime (sh-ctx-runtime ctx)))
    (define rt-with-bg (runtime-env-with-last-bg-pid rt* worker-pid))
    (define state0 (sh-ctx-with-runtime ctx rt-with-bg))
    (define job
      (runtime-add-job! jr worker-pid (list worker-pid)
                        description 'running 0))
    (io-write top-io (format "[~a] ~a\n" (job-id job) worker-pid))
    (io-flush top-io)
    (define with-fx
      (sh-ctx-add-effects
       state0
       (list (effect 'process/spawn (list "magicsh-worker" description))
             (effect 'job/background (job-id job)))))
    (values (sh-ctx-with-status with-fx 0) 0)))
