#lang racket

;;; rebuild/magicsh/env/racket-context.rkt
;;;
;;; Racket-side execution context: namespace, required modules and the
;;; session-side compile cache.  This is deliberately separate from shell
;;; config-env: `require`, ordinary Racket definitions and closures do not
;;; participate in shell snapshots or diffs.

(provide
 (struct-out racket-context)
 make-racket-context
 racket-context-cache-ref
 racket-context-cache-set!
 racket-context-with-require)

;; cache and generation are session-local mutable registers; they never enter
;; config snapshots.
(struct racket-context
  (namespace requires
   [cache #:mutable]
   [generation #:mutable])
  #:transparent)

(define (make-racket-context
         #:namespace [namespace (make-base-namespace)]
         #:requires [requires '()])
  (unless (namespace? namespace)
    (error 'make-racket-context "expected namespace, got: ~s" namespace))
  (unless (list? requires)
    (error 'make-racket-context "requires must be a list, got: ~s" requires))
  (racket-context namespace requires (make-hash) 0))

(define (racket-context-cache-ref rctx key [default #f])
  (hash-ref (racket-context-cache rctx) key default))

(define (racket-context-cache-set! rctx key value)
  (hash-set! (racket-context-cache rctx) key value)
  value)

;; Adding a Racket-side dependency advances the generation so compiled
;; command-spec caches keyed by generation are rebuilt.
;; Pure update: returns a context with the dependency recorded and the cache
;; generation bumped so compiled handlers are rebuilt.  The mutable compile
;; cache object is shared with the original context.
(define (racket-context-with-require rctx dep)
  (define rctx*
    (struct-copy racket-context rctx
                 [requires (append (racket-context-requires rctx) (list dep))]))
  (set-racket-context-generation! rctx*
                                  (add1 (racket-context-generation rctx*)))
  rctx*)
