#lang racket

;;; magicsh/repl/prompt-api.rkt - user-facing prompt generator API
;;;
;;; Attached to the session namespace alongside repl/api.rkt so boot-r and the
;;; repl can install prompt generators:
;;;
;;;   (define my-prompt
;;;     (prompt-concat
;;;       (prompt-segment "magicsh" #:fg (prompt-rgb 255 200 0))
;;;       (prompt-text ":")
;;;       (prompt-color (prompt-rgb 120 200 255) prompt-cwd-short)
;;;       (prompt-text " $ ")))
;;;   (set-shell-prompt! my-prompt)
;;;
;;; A prompt generator is a procedure (prompt-context -> prompt-output), where
;;; prompt-output is a plain string, a prompt-segment with optional RGB color,
;;; or a list of outputs.  The generator closure is stored in racket-context's
;;; runtime cache, not in config-env snapshots.

(require "../prompt.rkt"
         "../exec/session-hook.rkt")

(provide
 prompt-context?

 ;; styled output values
 prompt-rgb
 prompt-rgb?
 prompt-rgb-r
 prompt-rgb-g
 prompt-rgb-b
 prompt-color?
 prompt-segment
 prompt-segment?
 prompt-segment-text
 prompt-segment-fg
 prompt-segment-bg
 prompt-segment-attrs
 prompt-output?

 ;; combinators
 prompt-text
 prompt-concat
 prompt-join
 prompt-if
 prompt-when
 prompt-map
 prompt-wrap
 prompt-format
 prompt-color
 prompt-style

 ;; state readers
 prompt-cwd
 prompt-cwd-short
 prompt-cwd-base
 prompt-previous-cwd
 prompt-previous-cwd-short
 prompt-status
 prompt-mode
 prompt-shell-name
 prompt-user
 prompt-host
 prompt-now
 prompt-var

 ;; installation + shell s-expression capture
 set-prompt!
 set-shell-prompt!
 set-repl-prompt!
 prompt-run/string)

(define (prompt-set-context who gen)
  (unless (prompt-generator? gen)
    (error who "expected a procedure accepting one prompt-context argument, got: ~s" gen))
  (define-values (_cfg _rt rctx) (call-env-hook))
  rctx)

(define (set-shell-prompt! gen)
  (define rctx (prompt-set-context 'set-shell-prompt! gen))
  (prompt-generator-set! rctx 'shell gen)
  (call-effect-hook 'prompt/set 'shell)
  (void))

(define (set-repl-prompt! gen)
  (define rctx (prompt-set-context 'set-repl-prompt! gen))
  (prompt-generator-set! rctx 'repl gen)
  (call-effect-hook 'prompt/set 'repl)
  (void))

(define (set-prompt! gen)
  (define rctx (prompt-set-context 'set-prompt! gen))
  (prompt-generator-set! rctx 'shell gen)
  (prompt-generator-set! rctx 'repl gen)
  (call-effect-hook 'prompt/set 'both)
  (void))

;; Run a shell s-expression computation / shell source against the prompt
;; context's session snapshot, capturing stdout.  Any config/runtime changes
;; produced by the computation are intentionally not committed back to the
;; UI session; prompt generation should be observational.  This call is
;; synchronous, so expensive commands should be cached by the user.
(define (prompt-run/string ctx spec)
  (unless (prompt-context? ctx)
    (error 'prompt-run/string "expected prompt-context, got: ~s" ctx))
  (define run-string (prompt-context-run-string ctx))
  (unless (procedure? run-string)
    (error 'prompt-run/string "prompt-context has no run-string capability"))
  (run-string spec))
