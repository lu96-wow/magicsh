#lang racket

;;; rebuild/magicsh/completion/sexp.rkt
;;;
;;; S-expression completion provider adapting the existing pure Racket
;;; completion candidate generator to the shared completion-provider algebra.

(require racket/list
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../racket/completion.rkt"
         "../session.rkt"
         "core.rkt")

(provide sexp-completion-provider)

(define (cached-namespace-completion-names rctx)
  (or (racket-context-cache-ref rctx 'racket-completion-namespace-symbols #f)
      (let ([names (racket-namespace-completion-names
                    (racket-context-namespace rctx))])
        (racket-context-cache-set! rctx 'racket-completion-namespace-symbols names)
        names)))

(define sexp-completion-provider
  (λ (req)
    (define session (completion-request-source req))
    (define cfg (session-config-env session))
    (define rctx (session-racket-context session))
    (define rt (session-runtime-env session))
    (define prefix (completion-request-prefix req))
    (define seed
      (append (map symbol->string (config-env-def-keys cfg))
              (cached-namespace-completion-names rctx)))
    (define names
      (racket-completion-candidates
       (completion-request-text req)
       (completion-request-line req)
       (completion-request-col req)
       #:prefix prefix
       #:seed seed
       #:session-specs (racket-context-require-specs rctx)
       #:base-dir (runtime-env-cwd rt)
       #:cache (racket-context-cache rctx)))
    ;; Preserve the existing Racket completion ranking by using list order as
    ;; priority (run-completion sorts lower priority first).
    (for/list ([name (in-list names)]
               [i (in-naturals)])
      (candidate name #:kind 'sexp #:priority i))))
