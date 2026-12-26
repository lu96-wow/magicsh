#lang racket

;;; magicsh/env/runtime.rkt
;;;
;;; runtime-env is the per-session/process context.  It is intentionally NOT
;;; part of config snapshots/diffs:
;;;   * cwd          : current shell working directory (changed only by cd)
;;;   * inherited-env: process environment captured at startup / host sync
;;;   * status       : $?
;;;   * args         : positional parameters
;;;   * previous-cwd : OLDPWD register for `cd -`
;;;   * shell-state  : immutable shell runtime registers (options, aliases,
;;;                    traps, hash table, getopts cursor, umask, $0, $!, fds)
;;;   * extra        : host/job runtime registers supplied by the session host
;;;                    (includes 'interactive? for the REPL session)

(require "process-env.rkt"
         "shell-state.rkt")

(provide
 (struct-out runtime-env)
 initial-runtime-env
 runtime-env-with-cwd
 runtime-env-with-previous-cwd
 runtime-env-with-inherited-env
 runtime-env-with-status
 runtime-env-with-args
 runtime-env-with-shell-state
 runtime-env-options
 runtime-env-with-options
 runtime-env-with-extra
 runtime-env-interactive?
 runtime-env-with-interactive
 runtime-env-worker-job?
 runtime-env-with-worker-job
 runtime-env-arg-ref
 runtime-env-shell-name
 runtime-env-with-shell-name
 runtime-env-last-bg-pid
 runtime-env-with-last-bg-pid
 runtime-env-umask
 runtime-env-with-umask)

(struct runtime-env
  (cwd inherited-env status args previous-cwd shell-state extra)
  #:transparent)

(define (initial-runtime-env
         #:cwd [cwd (clean-path-string (current-directory))]
         #:env [env (process-environment-hash)]
         #:status [status 0]
         #:args [args '()]
         #:previous-cwd [previous-cwd #f]
         #:options [options (hash)]
         #:shell-name [shell-name "magicsh"]
         #:umask [umask (initial-process-umask)]
         #:interactive? [interactive? #f]
         #:extra [extra (hash)])
  (runtime-env (clean-path-string cwd)
               env
               status
               args
               previous-cwd
               (make-shell-state #:options options
                                 #:umask umask
                                 #:shell-name shell-name)
               (if interactive?
                   (hash-set extra 'interactive? #t)
                   extra)))

(define (runtime-env-with-cwd rt cwd)
  (struct-copy runtime-env rt [cwd (clean-path-string cwd)]))

(define (runtime-env-with-previous-cwd rt cwd)
  (struct-copy runtime-env rt [previous-cwd (and cwd (clean-path-string cwd))]))

(define (runtime-env-with-inherited-env rt env)
  (unless (hash? env)
    (error 'runtime-env-with-inherited-env "expected hash, got: ~s" env))
  (struct-copy runtime-env rt [inherited-env env]))

(define (runtime-env-with-status rt status)
  (unless (exact-integer? status)
    (error 'runtime-env-with-status "expected integer status, got: ~s" status))
  (struct-copy runtime-env rt [status status]))

(define (runtime-env-with-args rt args)
  (unless (list? args)
    (error 'runtime-env-with-args "expected list of args, got: ~s" args))
  (struct-copy runtime-env rt [args args]))

(define (runtime-env-with-shell-state rt shell-state)
  (unless (shell-state? shell-state)
    (error 'runtime-env-with-shell-state
           "expected shell-state, got: ~s" shell-state))
  (if (eq? shell-state (runtime-env-shell-state rt))
      rt
      (struct-copy runtime-env rt [shell-state shell-state])))

(define (runtime-env-options rt)
  (shell-state-options (runtime-env-shell-state rt)))

(define (runtime-env-with-options rt options)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-options (runtime-env-shell-state rt) options)))

(define (runtime-env-with-extra rt key value)
  (struct-copy runtime-env rt [extra (hash-set (runtime-env-extra rt) key value)]))

(define (runtime-env-interactive? rt)
  (eq? #t (hash-ref (runtime-env-extra rt) 'interactive? #f)))

(define (runtime-env-with-interactive rt interactive?)
  (define extra (runtime-env-extra rt))
  (struct-copy runtime-env rt
               [extra (if interactive?
                          (hash-set extra 'interactive? #t)
                          (hash-remove extra 'interactive?))]))

;; True inside a background shell worker process.  Worker jobs share their
;; own pgroup with descendants and must not hand off the controlling tty.
(define (runtime-env-worker-job? rt)
  (eq? #t (hash-ref (runtime-env-extra rt) 'worker-job? #f)))

(define (runtime-env-with-worker-job rt worker?)
  (define extra (runtime-env-extra rt))
  (struct-copy runtime-env rt
               [extra (if worker?
                          (hash-set extra 'worker-job? #t)
                          (hash-remove extra 'worker-job?))]))

(define (runtime-env-arg-ref rt index [default #f])
  (define args (runtime-env-args rt))
  (if (and (>= index 0) (< index (length args)))
      (list-ref args index)
      default))

(define (runtime-env-shell-name rt)
  (shell-state-shell-name (runtime-env-shell-state rt)))

(define (runtime-env-with-shell-name rt name)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-shell-name (runtime-env-shell-state rt) name)))

(define (runtime-env-last-bg-pid rt)
  (shell-state-last-bg-pid (runtime-env-shell-state rt)))

(define (runtime-env-with-last-bg-pid rt pid)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-last-bg-pid (runtime-env-shell-state rt) pid)))

(define (runtime-env-umask rt)
  (shell-state-umask (runtime-env-shell-state rt)))

(define (runtime-env-with-umask rt mask)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-umask (runtime-env-shell-state rt) mask)))
