#lang racket

;;; rebuild/magicsh/racket/context.rkt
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
 racket-context-with-require
 racket-context-add-require!)

;; cache and generation are session-local mutable registers; they never enter
;; config snapshots.
(struct racket-context
  (namespace [requires #:mutable]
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
  (if (member dep (racket-context-requires rctx))
      rctx
      (let ([rctx*
             (struct-copy racket-context rctx
                          [requires (append (racket-context-requires rctx)
                                            (list dep))])])
        (set-racket-context-generation! rctx*
                                        (add1 (racket-context-generation rctx*)))
        rctx*)))

;; Record a require dependency in-place on the live session racket-context.
;; The namespace is shared mutable state inside rctx, so updating the same
;; struct keeps sessions holding the old value in sync while advancing the
;; compile generation so cached handlers are rebuilt with the new bindings.
(define (racket-context-add-require! rctx dep)
  (unless (racket-context? rctx)
    (error 'racket-context-add-require! "expected racket-context, got: ~s" rctx))
  (unless (member dep (racket-context-requires rctx))
    (set-racket-context-requires!
     rctx (append (racket-context-requires rctx) (list dep)))
    (set-racket-context-generation!
     rctx (add1 (racket-context-generation rctx))))
  rctx)
