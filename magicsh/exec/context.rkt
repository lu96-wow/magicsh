#lang racket

;;; magicsh/exec/context.rkt
;;;
;;; Explicit execution context threaded by every shell computation:
;;;   config-env      pure snapshot-able configuration
;;;   runtime-env     cwd / inherited env / $? / args (not snapshotted)
;;;   racket-context  Racket namespace + compile cache (not snapshotted)
;;;   io              read/write capability
;;;   host            process/terminal/job boundary
;;;   invoker         (ctx argv -> ctx' status) dynamic command dispatch hook
;;;   source-runner   (ctx source -> ctx' status) shell source/eval hook
;;;   effects-rev     accumulated semantic effect descriptors (reverse order)

(require "../env/config.rkt"
         "../env/runtime.rkt"
         "../jobs/table.rkt"
         "../racket/context.rkt"
         "io.rkt"
         "host.rkt"
         "effect.rkt")

(provide
 ;; sh-ctx is a public execution-frame value, but the reverse effect log is an
 ;; implementation detail; expose chronological sh-ctx-effects instead.
 sh-ctx?
 sh-ctx-config sh-ctx-runtime sh-ctx-racket-context
 sh-ctx-io sh-ctx-host sh-ctx-invoker sh-ctx-source-runner
 (struct-out effect)
 make-sh-ctx
 sh-ctx-with-config
 sh-ctx-with-runtime
 sh-ctx-with-racket-context
 sh-ctx-with-io
 sh-ctx-with-host
 sh-ctx-with-invoker
 sh-ctx-with-source-runner
 sh-ctx-eval-source
 sh-ctx-status
 sh-ctx-with-status
 sh-ctx-restore-isolated
 sh-ctx-effects
 sh-ctx-add-effect
 sh-ctx-add-effects)

(struct sh-ctx
  (config runtime racket-context io host invoker source-runner effects-rev)
  #:transparent)

(define (make-sh-ctx config runtime rctx io host
                      #:invoker [invoker #f]
                      #:source-runner [source-runner #f]
                      #:effects [effects '()])
  (sh-ctx config runtime rctx io host invoker source-runner (reverse effects)))

;; Chronological list of semantic effects recorded so far.
(define (sh-ctx-effects ctx)
  (effect-log->list (sh-ctx-effects-rev ctx)))

(define (sh-ctx-with-config ctx cfg)
  (struct-copy sh-ctx ctx [config cfg]))

(define (sh-ctx-with-runtime ctx rt)
  (struct-copy sh-ctx ctx [runtime rt]))

(define (sh-ctx-with-racket-context ctx rctx)
  (struct-copy sh-ctx ctx [racket-context rctx]))

(define (sh-ctx-with-io ctx io)
  (struct-copy sh-ctx ctx [io io]))

(define (sh-ctx-with-host ctx host)
  (struct-copy sh-ctx ctx [host host]))

(define (sh-ctx-with-invoker ctx invoker)
  (struct-copy sh-ctx ctx [invoker invoker]))

(define (sh-ctx-with-source-runner ctx source-runner)
  (struct-copy sh-ctx ctx [source-runner source-runner]))

(define (sh-ctx-eval-source ctx source)
  (define runner (sh-ctx-source-runner ctx))
  (unless (procedure? runner)
    (error 'sh-ctx-eval-source "execution context has no shell source runner"))
  (runner ctx source))

(define (sh-ctx-status ctx)
  (runtime-env-status (sh-ctx-runtime ctx)))

(define (sh-ctx-with-status ctx status)
  (cond
    [(= status (sh-ctx-status ctx)) ctx]
    [else (sh-ctx-with-runtime ctx
                               (runtime-env-with-status (sh-ctx-runtime ctx) status))]))

;; Restore parent shell state after an isolated stage/pipeline (subshell
;; semantics).  Keep the stage result's status and effects, and preserve the
;; shared mutable job-runtime register; do not leak config, cwd, args,
;; shell options, or the shell fd table back to the parent.
(define (sh-ctx-restore-isolated parent result status)
  (define pr (sh-ctx-runtime parent))
  (define rr (sh-ctx-runtime result))
  (define result-extra (runtime-env-extra rr))
  (define parent-extra (runtime-env-extra pr))
  (define extra*
    (if (hash-has-key? result-extra job-runtime-extra-key)
        (hash-set parent-extra job-runtime-extra-key
                  (hash-ref result-extra job-runtime-extra-key))
        parent-extra))
  (define rt* (struct-copy runtime-env pr
                           [status status]
                           [extra extra*]))
  (struct-copy sh-ctx result
               [config (sh-ctx-config parent)]
               [runtime rt*]))

(define (sh-ctx-add-effect ctx kind detail)
  (struct-copy sh-ctx ctx
               [effects-rev
                (effect-log-add (sh-ctx-effects-rev ctx) kind detail)]))

;; Append a chronological batch of effects in one step.
(define (sh-ctx-add-effects ctx fxs)
  (if (null? fxs)
      ctx
      (struct-copy sh-ctx ctx
                   [effects-rev
                    (effect-log-add-many (sh-ctx-effects-rev ctx) fxs)])))
