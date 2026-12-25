#lang racket

;;; Tests for interactive display tools through the public UI API: mode/theme
;;; operations, notices, snapshot IO, and profile key-command overrides.

(require rackunit
         racket/file
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/ui/render/styled.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/render/theme.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/apps/notices.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/core/input-view.rkt"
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

(test-case "mode/theme/notice APIs work directly"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 60))
  (define-values (st1 _c1 _e1) (ui-toggle-mode st0 ctx))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (check-true (input-view-locked? (ui-state-input st1)))
  (define-values (st2 _c2 _e2) (ui-set-theme st0 ctx (theme-preset 'mono)))
  (check-equal? (face-attrs (hash-ref (ui-state-theme st2) 'accent))
                '(bold underline))
  (define st3 (ui-notice st0 '("notice")))
  (check-equal? (ui-state-notices st3) '("notice"))
  (check-equal? (ui-state-notices (ui-clear-notices st3)) '()))

(test-case "colon-prefixed input is ordinary shell input, not a command language"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 10 #:cols 60))
  (define st1 (type-text st0 ctx ":help"))
  (check-equal? (ui-submit-plan st1) (list 'run-shell ":help"))
  (define-values (st2 _ctx2 _e2) (ui-submit st1 ctx))
  (check-equal? (input-view-text (ui-state-input st2)) "")
  (check-not-false (member (list 'run-source ":help") (log-items log)))
  (check-equal? (ui-state-notices st2) '()))

(test-case "profile key command overrides"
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
      (hash)
      (hash 'my-key (λ (st ctx arg)
                      (record! (list 'key arg))
                      (values (ui-notice st '("custom-key")) ctx #f)))
      (hash))))
  (define-values (st0 ctx _log)
    (make-test-ui profile #:rows 8 #:cols 60))
  (define-values (st1 _c1 _e1)
    (ui-handle-key st0 ctx #\k ctrl-mods))
  (check-true (ormap (λ (l) (regexp-match? #rx"custom-key" l))
                     (ui-state-notices st1)))
  (check-equal? (reverse (unbox calls))
                (list (list 'key (cons #\k ctrl-mods)))))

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
      ;; Saving again overwrites an existing snapshot file.
      (define-values (_sess1b msg1b) (save-session-snapshot! sess0 snap-path))
      (check-true (regexp-match? #rx"saved config snapshot" msg1b))
      (check-equal? (runtime-env-cwd (session-runtime-env sess1)) tmp)
      (define sess-default (make-test-session #:cwd tmp))
      (define-values (sess2 msg2)
        (load-session-snapshot! sess-default snap-path))
      (check-true (regexp-match? #rx"loaded config snapshot" msg2))
      (check-true (config-env-has-def? (session-config-env sess2) 'greet))
      (check-true (config-env-has-binding? (session-config-env sess2) "greet-who"))
      (check-equal? (runtime-env-cwd (session-runtime-env sess2)) tmp))
    (λ () (delete-directory/files tmp))))


(test-case "ui-save-snapshot / ui-load-snapshot domain actions use capabilities"
  (define calls (box '()))
  (define (record! x) (set-box! calls (cons x (unbox calls))))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile
                  #:rows 8 #:cols 60
                  #:save-snapshot
                  (lambda (sess path)
                    (record! (list 'save path))
                    (values sess (format "saved ~a" path)))
                  #:load-snapshot
                  (lambda (sess path)
                    (record! (list 'load path))
                    (values sess (format "loaded ~a" path)))))
  (define-values (st1 ctx1 exit1) (ui-save-snapshot st0 ctx "/tmp/a.snap"))
  (check-equal? exit1 #f)
  (check-equal? (reverse (unbox calls)) (list (list 'save "/tmp/a.snap")))
  (check-true (ormap (lambda (l) (regexp-match? #rx"saved /tmp/a[.]snap" l))
                     (ui-state-notices st1)))
  (define-values (st2 _ctx2 exit2) (ui-load-snapshot st1 ctx1 "/tmp/a.snap"))
  (check-equal? exit2 #f)
  (check-equal? (reverse (unbox calls))
                (list (list 'save "/tmp/a.snap") (list 'load "/tmp/a.snap")))
  (check-true (ormap (lambda (l) (regexp-match? #rx"loaded /tmp/a[.]snap" l))
                     (ui-state-notices st2))))
