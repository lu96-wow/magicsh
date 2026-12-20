#lang racket

;;; magicsh/ui/core/prompt-sync.rkt
;;;
;;; Pure UI state helpers that keep the prompt line and face override in sync
;;; when mode / cwd / theme changes.  Shared by controller and UI commands.

(require "../../env/runtime.rkt"
         "../../session.rkt"
         "state.rkt"
         "context.rkt"
         "../profile/profile-view.rkt"
         "input-view.rkt")

(provide
 ui-env-cwd
 ui-sync-input-prompt
 ui-state-with-mode
 ui-state-with-theme)

(define (ui-env-cwd ctx)
  (with-handlers ([exn? (λ (e) (current-directory))])
    (runtime-env-cwd (session-runtime-env (ui-context-session ctx)))))

(define (ui-sync-input-prompt st ctx)
  (define iv (ui-state-input st))
  (define prompt
    (profile-prompt-line (ui-context-profile ctx)
                         (input-view-mode iv)
                         (ui-state-theme st)
                         (ui-env-cwd ctx)))
  (ui-state-set-input st (input-view-set-prompt-line iv prompt)))

(define (ui-state-with-mode st ctx mode locked?)
  (ui-sync-input-prompt (ui-state-set-mode st mode locked?) ctx))

(define (ui-state-with-theme st ctx theme)
  (define iv (ui-state-input st))
  (define iv1 (input-view-set-face-override iv (theme-face-override theme)))
  (ui-sync-input-prompt
   (ui-state-set-theme (ui-state-set-input st iv1) theme)
   ctx))
