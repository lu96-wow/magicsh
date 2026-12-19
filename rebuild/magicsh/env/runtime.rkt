#lang racket

;;; rebuild/magicsh/env/runtime.rkt
;;;
;;; runtime-env is the per-session/process context.  It is intentionally NOT
;;; part of config snapshots/diffs:
;;;   * cwd          : current shell working directory (changed only by cd)
;;;   * inherited-env: process environment captured at startup / host sync
;;;   * status       : $?
;;;   * args         : positional parameters
;;;   * previous-cwd : OLDPWD register for `cd -`
;;;   * extra        : host/job runtime registers supplied by the session host

(require "process-env.rkt")

(provide
 (struct-out runtime-env)
 initial-runtime-env
 runtime-env-with-cwd
 runtime-env-with-previous-cwd
 runtime-env-with-inherited-env
 runtime-env-with-status
 runtime-env-with-args
 runtime-env-with-extra
 runtime-env-arg-ref)

(struct runtime-env
  (cwd inherited-env status args previous-cwd extra)
  #:transparent)

(define (initial-runtime-env
         #:cwd [cwd (clean-path-string (current-directory))]
         #:env [env (process-environment-hash)]
         #:status [status 0]
         #:args [args '()]
         #:previous-cwd [previous-cwd #f]
         #:extra [extra (hash)])
  (runtime-env (clean-path-string cwd)
               env
               status
               args
               previous-cwd
               extra))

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

(define (runtime-env-with-extra rt key value)
  (struct-copy runtime-env rt [extra (hash-set (runtime-env-extra rt) key value)]))

(define (runtime-env-arg-ref rt index [default #f])
  (define args (runtime-env-args rt))
  (if (and (>= index 0) (< index (length args)))
      (list-ref args index)
      default))
