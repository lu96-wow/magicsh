#lang racket

;;; magicsh - shell program execution boundary
;;;
;;; Shell source is parsed and compiled into a first-class computation over an
;;; explicit sh-ctx, then executed at this boundary.  Control flow lives in
;;; Racket itself inside the compiled computation.

(require racket/list
         "../syntax/parser.rkt"
         "../state.rkt"
         "../io.rkt"
         "../context.rkt"
         "../control.rkt"
         "../registry.rkt"
         "../jobs/table.rkt"
         "../../os/linux/signal.rkt"
         "computation.rkt"
         "transform.rkt")

(provide shell-run-program shell-run-source)

(define (shell-run-program st program top-io commands
                           [runtime (current-shell-runtime)])
  (install-signal-policy!)
  (define ctx (sh-ctx st top-io runtime commands))
  (define comp (program->computation program))
  (parameterize ([current-shell-runtime runtime]
                 [current-shell-commands commands]
                 [current-source-executor
                  (λ (source state io)
                    (define cctx (sh-ctx state io runtime commands))
                    (define-values (ctx* status)
                      (run-comp (source->computation source) cctx))
                    (values (sh-ctx-state ctx*) status))])
    (define-values (ctx* status) (run-comp comp ctx))
    (values (sh-ctx-state ctx*) status)))

(define (shell-run-source st source top-io commands
                          [runtime (current-shell-runtime)])
  (define program (parse-shell source))
  (shell-run-program st program top-io commands runtime))
