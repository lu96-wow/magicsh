#lang racket

;;; magicsh/racket/context.rkt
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
 racket-context-add-require!
 racket-context-require-specs
 racket-context-add-require-specs!
 racket-context-local-defs
 racket-context-record-local-defs!)

;; cache and generation are session-local mutable registers; they never enter
;; config snapshots.
(struct racket-context
  (namespace [requires #:mutable]
   [cache #:mutable]
   [generation #:mutable])
  #:transparent)

;; Match the normal Racket REPL language environment: base bindings are
;; available at phase 0 and also in the transformer phase.  Without the
;; for-syntax require, `(define-syntax name (lambda (stx) ...))` fails with
;; "lambda: unbound identifier ... in the transformer phase".
(define (default-racket-namespace)
  (define ns (make-base-namespace))
  (namespace-require '(for-syntax racket/base) ns)
  ns)

(define (make-racket-context
         #:namespace [namespace (default-racket-namespace)]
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
;; Raw require specs (including only-in / prefix-in / rename-in wrappers) are
;; kept in the session-local cache for completion/docs name resolution.  They
;; are runtime data only and never enter config snapshots.
(define (racket-context-require-specs rctx)
  (racket-context-cache-ref rctx 'racket-require-specs '()))

(define (racket-context-add-require-specs! rctx specs)
  (define old (racket-context-require-specs rctx))
  (define new (remove-duplicates (append old specs) equal?))
  (racket-context-cache-set! rctx 'racket-require-specs new)
  rctx)

;; Top-level Racket definitions recorded from evaluated repl source, used to
;; show local definition snippets in the docs window across submissions.
(define (racket-context-local-defs rctx)
  (racket-context-cache-ref rctx 'racket-local-defs (hash)))

(define (racket-context-record-local-defs! rctx defs)
  (unless (hash? defs)
    (error 'racket-context-record-local-defs! "expected hash, got: ~s" defs))
  (define old (racket-context-local-defs rctx))
  (define merged
    (for/fold ([h old]) ([(name snippet) (in-hash defs)])
      (hash-set h (if (string? name) name (format "~a" name)) snippet)))
  (racket-context-cache-set! rctx 'racket-local-defs merged)
  rctx)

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
