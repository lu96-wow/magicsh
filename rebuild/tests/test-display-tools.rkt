#lang racket

;;; Tests for interactive display tools: colon commands, env/diff panel,
;;; help panel, mode/theme switch, snapshot IO, and profile command overrides.

(require rackunit
         racket/file
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/ui/styled.rkt"
         "../magicsh/ui/display-profile.rkt"
         "../magicsh/ui/theme.rkt"
         "../magicsh/ui/colon-command.rkt"
         "../magicsh/ui/state.rkt"
         "../magicsh/ui/context.rkt"
         "../magicsh/ui/controller.rkt"
         "../magicsh/ui/default-view.rkt"
         "../magicsh/ui/input-view.rkt"
         "../magicsh/session.rkt"
         "../magicsh/editor/command.rkt"
         "../magicsh/editor/keymap.rkt"
         "../magicsh/app/snapshot-ops.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(test-case "colon command parser and docs"
  (check-true (colon-command? ":env"))
  (check-true (colon-command? "  :diff foo"))
  (check-false (colon-command? "echo hi"))
  (define-values (name args) (parse-colon-command ":theme bright"))
  (check-equal? name "theme")
  (check-equal? args '("bright"))
  (define-values (n2 a2) (parse-colon-command ":snapshot-save"))
  (check-equal? n2 "snapshot-save")
  (check-equal? a2 '())
  (check-true (pair? colon-command-docs)))

(test-case "colon :env/:help/:close/:mode work through submit"
  (define cfg1
    (config-env-bind-shell-command
     (config-env-define-sh default-config-env '(greet who)
                           '(sh-cmd "echo" who))
     "greet-who" 'greet))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:cfg cfg1 #:rows 16 #:cols 70))
  (define-values (st1 _ctx1 _e1) (ui-submit (type-text st0 ctx ":env") ctx))
  (check-equal? (input-view-text (ui-state-input st1)) "")
  (check-true (config-diff? (ui-state-config-diff st1)))
  (define text1 (screen-text (ui-render st1 ctx)))
  (check-true (regexp-match? #rx"config-env diff" text1))
  (check-true (regexp-match? #rx"added-defs.*greet" text1))

  (define-values (st2 _c2 _e2) (ui-submit (type-text st0 ctx ":help") ctx))
  (check-true (ui-state-show-help? st2))
  (check-true (regexp-match? #rx":snapshot-save"
                             (screen-text (ui-render st2 ctx))))

  (define-values (st3 _c3 _e3) (ui-submit st2 ctx))
  (check-true (ui-state-show-help? st3))
  (define-values (st3b _c3b _e3b)
    (ui-submit (type-text st0 ctx ":close") ctx))
  (check-false (ui-state-show-help? st3b))

  (define-values (st4 _c4 _e4)
    (ui-submit (type-text st0 ctx ":mode sexp") ctx))
  (check-equal? (input-view-mode (ui-state-input st4)) 'sexp)
  (check-true (input-view-locked? (ui-state-input st4)))
  (check-equal? (screen-row-text (ui-render st4 ctx) 0) "magicsh(sexp)> "))

(test-case "colon :theme and :clear update state"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 60))
  (define-values (st1 _ctx1 _e1)
    (ui-submit (type-text st0 ctx ":theme mono") ctx))
  (check-equal? (face-attrs (hash-ref (ui-state-theme st1) 'accent))
                '(bold underline))
  (define st2 (ui-notice st0 '("notice")))
  (check-equal? (ui-state-notices st2) '("notice"))
  (define-values (st3 _c3 _e3) (ui-submit (type-text st2 ctx ":clear") ctx))
  (check-equal? (ui-state-notices st3) '()))

(test-case "snapshot colon commands call capabilities and update session"
  (define cfg1
    (config-env-set-exported-var default-config-env "FOO" "bar"))
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 10 #:cols 60))
  (define-values (st1 ctx1 _e1)
    (ui-submit (type-text st0 ctx ":snapshot-save /tmp/x.snap") ctx))
  (check-not-false (member (list 'save-snapshot "/tmp/x.snap")
                           (log-items log)))
  (check-true (ormap (λ (l) (regexp-match? #rx"saved /tmp/x.snap" l))
                     (ui-state-notices st1)))
  (check-equal? (ui-context-session ctx1) (ui-context-session ctx))

  ;; load capability may replace session config-env
  (define-values (st2 ctx2 _log2)
    (make-test-ui
     default-display-profile
     #:load-snapshot (λ (sess path)
                       (define cfg* (config-env-set-exported-var
                                     (session-config-env sess) "LOADED" "yes"))
                       (values (struct-copy session sess [config-env cfg*])
                               (format "loaded ~a" path)))))
  (define-values (st3 ctx3 _e3)
    (ui-handle-colon st2 ctx2 ":snapshot-load /tmp/y.snap"))
  (check-equal? (config-env-var (session-config-env (ui-context-session ctx3))
                               "LOADED")
                "yes")
  (check-true (ormap (λ (l) (regexp-match? #rx"loaded /tmp/y.snap" l))
                     (ui-state-notices st3))))

(test-case "profile command overrides for colon and key"
  (define calls (box '()))
  (define (record! x) (set-box! calls (cons x (unbox calls))))
  (define profile
    (display-profile-overlay
     default-display-profile
     (display-profile
      (hash) (hash)
      (hash 'shell (compile-keymap
                    (list (binding "C-k"
                                   (make-command 'my-key (λ args (void)))))))
      (hash) '()
      (hash "my-colon" (λ (st ctx args)
                         (record! (list 'colon args))
                         (values (ui-notice st '("custom-colon")) ctx #f))
            'my-key (λ (st ctx arg)
                      (record! (list 'key arg))
                      (values (ui-notice st '("custom-key")) ctx #f)))
      (hash))))
  (define-values (st0 ctx _log)
    (make-test-ui profile #:rows 8 #:cols 60))
  (define-values (st1 _c1 _e1)
    (ui-handle-key st0 ctx #\k ctrl-mods))
  (check-true (ormap (λ (l) (regexp-match? #rx"custom-key" l))
                     (ui-state-notices st1)))
  (define-values (st2 _c2 _e2)
    (ui-submit (type-text st0 ctx ":my-colon a b") ctx))
  (check-true (ormap (λ (l) (regexp-match? #rx"custom-colon" l))
                     (ui-state-notices st2)))
  (check-equal? (reverse (unbox calls))
                (list (list 'key (cons #\k ctrl-mods))
                      (list 'colon '("a" "b")))))

(test-case "session snapshot file IO saves/loads config-env only"
  (define tmp (path->string (make-temporary-file "magicsh-ui-snap-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define snap-path (build-path tmp "cfg.snap"))
      (define cfg1
        (config-env-bind-shell-command
         (config-env-define-sh default-config-env '(greet who)
                               '(sh-cmd "echo" who))
         "greet-who" 'greet))
      (define sess0 (make-test-session #:cfg cfg1 #:cwd tmp))
      (define-values (sess1 msg1) (save-session-snapshot! sess0 snap-path))
      (check-true (file-exists? snap-path))
      (check-true (regexp-match? #rx"saved config snapshot" msg1))
      (check-equal? (runtime-env-cwd (session-runtime-env sess1)) tmp)
      (define sess-default (make-test-session #:cwd tmp))
      (define-values (sess2 msg2)
        (load-session-snapshot! sess-default snap-path))
      (check-true (regexp-match? #rx"loaded config snapshot" msg2))
      (check-true (config-env-has-def? (session-config-env sess2) 'greet))
      (check-true (config-env-has-binding? (session-config-env sess2) "greet-who"))
      (check-equal? (runtime-env-cwd (session-runtime-env sess2)) tmp))
    (λ () (delete-directory/files tmp))))
