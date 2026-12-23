#lang racket

;;; magicsh/ui/core/prompt-sync.rkt
;;;
;;; Pure UI state helpers that keep the prompt line and face override in sync
;;; when mode / cwd / theme / session state changes.  Shared by controller and
;;; UI commands.

(require racket/date
         "../../env/effective.rkt"
         "../../env/runtime.rkt"
         "../../exec/io.rkt"
         "../../prompt.rkt"
         "../../session.rkt"
         "state.rkt"
         "context.rkt"
         "../profile/profile-view.rkt"
         "input-view.rkt")

(provide
 ui-env-cwd
 prompt-context-for-session
 ui-sync-input-prompt
 ui-state-with-mode
 ui-state-with-theme)

(define (ui-env-cwd ctx)
  (with-handlers ([exn? (λ (_e) (current-directory))])
    (runtime-env-cwd (session-runtime-env (ui-context-session ctx)))))

(define (stringify-var v)
  (cond
    [(not v) #f]
    [(string? v) v]
    [(bytes? v) (bytes->string/utf-8 v #\uFFFD)]
    [(symbol? v) (symbol->string v)]
    [else (format "~a" v)]))

(define (shell-var-string cfg rt name)
  (stringify-var (shell-var-ref cfg rt name)))

(define (nonempty-string v)
  (and (string? v) (positive? (string-length v)) v))

;; Build the immutable snapshot passed to prompt generators.  `cwd` may be
;; supplied by the caller to keep initial state construction aligned with the
;; session's runtime-env; otherwise runtime-env cwd is used.
(define (session-error-port session)
  (define p (io-err-port (session-io session)))
  (if (and p (output-port? p)) p (current-error-port)))

(define (make-prompt-run-string session)
  (λ (spec)
    (define out (open-output-string))
    (define io (io-ports (open-input-string "") out
                         (session-error-port session)))
    (session-run-source session spec #:io io)
    (get-output-string out)))

(define (prompt-context-for-session session mode
                                    [cwd #f]
                                    [now #f])
  (define cfg (session-config-env session))
  (define rt (session-runtime-env session))
  (define actual-cwd
    (or cwd (runtime-env-cwd rt)))
  (define user
    (or (nonempty-string (shell-var-string cfg rt "USER"))
        (nonempty-string (shell-var-string cfg rt "LOGNAME"))
        ""))
  (define host
    (or (nonempty-string (shell-var-string cfg rt "HOSTNAME"))
        ""))
  (prompt-context mode
                  actual-cwd
                  (or (runtime-env-previous-cwd rt) "")
                  (runtime-env-status rt)
                  (runtime-env-shell-name rt)
                  user
                  host
                  (or now (current-date))
                  cfg
                  rt
                  session
                  (make-prompt-run-string session)))

(define (ui-sync-input-prompt st ctx)
  (define iv (ui-state-input st))
  (define sess (ui-context-session ctx))
  (define mode (input-view-mode iv))
  (define pctx (prompt-context-for-session sess mode (ui-env-cwd ctx)))
  (define prompt
    (profile-prompt-line (ui-context-profile ctx)
                         pctx
                         (ui-state-theme st)))
  (ui-state-set-input st (input-view-set-prompt-line iv prompt)))

(define (ui-state-with-mode st ctx mode locked?)
  (ui-sync-input-prompt (ui-state-set-mode st mode locked?) ctx))

(define (ui-state-with-theme st ctx theme)
  (define iv (ui-state-input st))
  (define iv1 (input-view-set-face-override iv (theme-face-override theme)))
  (ui-sync-input-prompt
   (ui-state-set-theme (ui-state-set-input st iv1) theme)
   ctx))
