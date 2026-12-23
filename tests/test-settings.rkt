#lang racket

;;; Tests for centralized app settings: completion/docs switches and tunables.

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/settings.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/window.rkt"
         "../magicsh/ui/core/stack.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/apps/docs.rkt"
         "../magicsh/docs/model.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (press st ctx key mods)
  (define-values (s c e) (ui-handle-key st ctx key mods))
  (values s c e))

(define (query-docs st ctx)
  (define-values (s1 c1 _e1) (press st ctx #\x ctrl-mods))
  (define-values (s2 c2 e2) (press s1 c1 #\d no-mods))
  (values s2 c2 e2))

(test-case "central settings expose completion/docs switches with defaults"
  (define cs (app-settings-completion default-settings))
  (define ds (app-settings-docs default-settings))
  (check-true (completion-settings-enabled? cs))
  (check-true (completion-settings-shell-enabled? cs))
  (check-true (completion-settings-repl-auto? cs))
  (check-equal? (completion-settings-delay-ms cs) 600)
  (check-equal? (completion-settings-max-rows cs) 6)
  (check-true (docs-settings-enabled? ds))
  (check-true (docs-settings-follow-completion? ds))
  (check-equal? (docs-settings-preferred-height ds) 10)
  (check-equal? (docs-settings-history-limit ds) 20)
  (check-exn exn:fail?
             (λ () (make-app-settings #:completion-delay-ms 0)))
  (check-exn exn:fail?
             (λ () (make-app-settings #:docs-enabled? 'yes))))

(test-case "completion master and shell/repl switches are honored"
  (define off (make-app-settings #:completion-enabled? #f))
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60
                  #:settings off))
  (define st1 (type-text st0 ctx "e"))
  (check-false (ui-completion-open? st1))
  (check-false (ui-completion-auto-pending st1))
  (define-values (st2 _c2 _e2) (press st1 ctx 'tab no-mods))
  (check-false (ui-completion-open? st2))
  (define-values (st3 _c3 _e3) (press st1 ctx #\o ctrl-mods))
  (check-false (ui-completion-open? st3))

  ;; shell completion can be disabled while repl completion stays enabled.
  (define shell-off
    (make-app-settings #:completion-shell-enabled? #f))
  (define-values (s0 c0 _l0)
    (make-test-ui default-display-profile #:rows 16 #:cols 60
                  #:settings shell-off))
  (define s1 (type-text s0 c0 "e"))
  (define-values (s2 _sc2 _se2) (press s1 c0 'tab no-mods))
  (check-false (ui-completion-open? s2))
  ;; repl manual refresh still works
  (define-values (sr _cr _er) (press s0 c0 #\t ctrl-mods))
  (define srt (type-text sr c0 "str"))
  (check-true (completion-pending? (ui-completion-auto-pending srt)))
  (define sr2 (ui-completion-refresh srt c0))
  (check-true (ui-completion-open? sr2)))

(test-case "repl auto switch, custom delay, and max-rows are honored"
  (define settings
    (make-app-settings #:completion-repl-auto? #f))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60
                  #:settings settings))
  (define-values (st1 _c1 _e1) (press st0 ctx #\t ctrl-mods))
  (define st2 (type-text st1 ctx "str"))
  (check-false (completion-pending? (ui-completion-auto-pending st2)))
  (check-false (ui-completion-open? st2))
  ;; explicit refresh still opens even when auto is off.
  (define st3 (ui-completion-refresh st2 ctx))
  (check-true (ui-completion-open? st3))

  (define tuned
    (make-app-settings #:completion-delay-ms 120
                       #:completion-max-rows 2))
  (define-values (t0 c0 _l0)
    (make-test-ui default-display-profile #:rows 16 #:cols 60
                  #:settings tuned))
  (define-values (t1 _tc1 _te1) (press t0 c0 #\t ctrl-mods))
  (define t2 (type-text t1 c0 "str"))
  (check-equal? (completion-pending-delay-ms
                 (ui-completion-auto-pending t2))
                120)
  (define t3 (fire-completion-timer t2 c0))
  (check-true (ui-completion-open? t3))
  (define cw (bottom-stack-ref (ui-state-stack t3) 'completion))
  (check-equal? (window-preferred-height cw) 4))

(test-case "docs switch disables open/query/follow and closes on runtime disable"
  (define off (make-app-settings #:docs-enabled? #f))
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60
                  #:settings off))
  (define st1 (type-text st0 ctx "echo"))
  (define-values (st2 _c2 _e2) (press st1 ctx #\d ctrl-mods))
  (check-false (ui-docs-open? st2))
  (define-values (st3 _ctx3 _e3) (query-docs st1 ctx))
  (check-false (ui-docs-open? st3))
  (check-false
   (for/or ([x (in-list (log-items log))])
     (and (pair? x) (eq? (car x) 'docs-submit))))

  ;; Disabling docs at runtime closes an already-open docs window.
  (define-values (n0 nc0 _nl0)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define n1 (type-text n0 nc0 "echo"))
  (define-values (n2 _nc2 _ne2) (press n1 nc0 #\d ctrl-mods))
  (check-true (ui-docs-open? n2))
  (define-values (n3 _nc3 _ne3)
    (ui-set-settings n2 nc0 (make-app-settings #:docs-enabled? #f)))
  (check-false (ui-docs-open? n3)))

(test-case "docs follow switch and custom height/history limit are honored"
  (define settings
    (make-app-settings #:docs-follow-completion? #f
                       #:docs-preferred-height 5
                       #:docs-history-limit 2))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60
                  #:settings settings))
  (define st1 (type-text st0 ctx "echo"))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (define dw (bottom-stack-ref (ui-state-stack st2) 'docs))
  (check-equal? (window-preferred-height dw) 5)

  ;; Completion selection does not update docs when follow is off.
  (define st3-typed (type-text (ui-state-set-input-view-text st2 "") ctx2 "e"))
  (define-values (st3 _ct _et) (press st3-typed ctx2 'tab no-mods))
  (check-true (ui-completion-open? st3))
  (define-values (st4 _c4 _e4) (press st3 ctx2 'down no-mods))
  (check-equal? (completion-state-index (ui-state-completion st4)) 1)
  (check-equal? (docs-state-name (ui-state-docs st4)) "echo")
  (check-true (ui-docs-open? st4)))

(test-case "docs history limit trims older entries"
  (define settings
    (make-app-settings #:docs-history-limit 2))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60
                  #:settings settings))
  (define (local-doc st name)
    (define st* (ui-state-set-input-view-text st name))
    ;; query local docs directly for each known builtin
    (ui-docs-query st* ctx 'manual))
  (define st1 (local-doc st0 "echo"))
  (define st2 (local-doc st1 "pwd"))
  (define st3 (local-doc st2 "type"))
  (check-true (<= (length (docs-state-entries (ui-state-docs st3))) 2))
  (check-equal? (docs-state-name (ui-state-docs st3)) "type"))
