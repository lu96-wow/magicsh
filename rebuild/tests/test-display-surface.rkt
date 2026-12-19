#lang racket

;;; Tests for pure rendering primitives, display-profile resolution, default
;;; renderer/panels, and the screen-present host boundary.

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/ui/styled.rkt"
         "../magicsh/ui/geometry.rkt"
         "../magicsh/ui/viewport.rkt"
         "../magicsh/ui/op.rkt"
         "../magicsh/ui/frame.rkt"
         "../magicsh/ui/workspace.rkt"
         "../magicsh/ui/prompt.rkt"
         "../magicsh/ui/theme.rkt"
         "../magicsh/ui/input-mode.rkt"
         "../magicsh/ui/display-profile.rkt"
         "../magicsh/ui/profile-view.rkt"
         "../magicsh/ui/state.rkt"
         "../magicsh/ui/controller.rkt"
         "../magicsh/ui/input-view.rkt"
         "../magicsh/ui/panel.rkt"
         "../magicsh/ui/panels.rkt"
         "../magicsh/ui/default-view.rkt"
         "../magicsh/render/host.rkt"
         "../magicsh/render/sink.rkt"
         "../magicsh/editor/command.rkt"
         "../magicsh/editor/keymap.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))

(test-case "pure rendering primitives and ANSI sink"
  (define sl (styled-line-append (styled-line-from-string "ab")
                                 (styled-line-from-string "cd")))
  (check-equal? (styled-line->string sl) "abcd")
  (define bytes (ops->bytes (list (op-styled-text "hi" (make-face #:fg 'red))
                                  (op-newline))))
  (check-true (regexp-match? #rx"\033\\[" (bytes->string/utf-8 bytes)))
  (define screen (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (screen-row-text screen 0) "ok")
  (define same (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (render-frame-ops screen same 0 0) '())
  (define changed (make-screen 4 1 (list (list (make-run 0 "hi" #f))) '() '()))
  (check-true (pair? (render-frame-ops screen changed 0 0)))
  (define vp (make-viewport (vector (styled-line-from-string "abcdef")) 0 0 0 3 2 'wrap))
  (check-equal? (vector-length (viewport-vrows vp)) 2)
  (check-equal? (plain-lines->screen '("one" "two") 5 2)
                (make-screen 5 2
                             (vector (list (make-run 0 "one" #f))
                                     (list (make-run 0 "two" #f)))
                             '() '())))

(test-case "theme/prompt/mode token resolution is pure"
  (define profile
    (display-profile-overlay
     default-display-profile
     (display-profile (hash 'accent (make-face #:fg 'green)
                            'prompt (make-face #:fg 'blue #:attrs '(bold)))
                      (hash 'shell 'default-shell-prompt)
                      (hash)
                      (hash)
                      '() (hash) (hash))))
  (check-true (face? (resolve-theme-face profile 'accent)))
  (check-equal? (face-fg (resolve-theme-face profile 'accent)) 'green)
  (check-equal? (face-fg (resolve-theme-face profile 'prompt)) 'blue)
  ;; `default token resolves to the default-theme face for that role
  (check-true (face? (resolve-theme-face default-display-profile 'accent)))
  (define ansi (prompt-spec->styled-line "\u001b[31mX\u001b[0m "))
  (check-equal? (styled-line-text ansi) "X ")
  (check-true (vector? (styled-line-faces ansi)))
  (check-equal? (face-fg (styled-line-face ansi 0)) 'red)
  (check-equal? (input-mode-name (resolve-input-mode default-display-profile 'shell))
                'shell)
  (check-equal? (input-mode-submit-policy
                 (resolve-input-mode default-display-profile 'sexp))
                'balanced))

(test-case "display-profile keymap overlay merges layers with default UI keys"
  (define base
    (display-profile-overlay
     default-display-profile
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F1" (make-command 'help (λ () (void)))))))
                      (hash) '() (hash) (hash))))
  (define over
    (display-profile-overlay
     base
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F2" (make-command 'other (λ () (void)))))))
                      (hash) '() (hash) (hash))))
  (define km (profile->keymap over))
  (define (lookup spec)
    (define-values (k m) (parse-key-spec spec))
    (define c (keymap-lookup km k m '(shell editor global)))
    (and c (command-name c)))
  (check-equal? (lookup "F1") 'help)
  (check-equal? (lookup "F2") 'other)
  (check-equal? (lookup "enter") 'submit)
  (check-equal? (lookup "C-l") 'clear-notices))

(test-case "default UI render/update/resize"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define scr (ui-render st0 ctx))
  (check-equal? (screen-width scr) 40)
  (check-equal? (screen-height scr) 8)
  (check-equal? (screen-row-text scr 0) "magicsh:/work $ ")
  (define cur (screen-primary-cursor scr))
  (check-true (cursor? cur))
  (check-equal? (cursor-row cur) 0)
  (check-equal? (cursor-column cur) (string-length "magicsh:/work $ "))

  (define-values (st1 _ctx1 _e1)
    (ui-handle-key st0 ctx #\a no-mods))
  (check-equal? (screen-row-text (ui-render st1 ctx) 0) "magicsh:/work $ a")
  (define-values (st2 _ctx2 _e2)
    (ui-handle-key st1 ctx 'backspace no-mods))
  (check-equal? (input-view-text (ui-state-input st2)) "")

  (define st3 (ui-resize st0 10 50))
  (define scr3 (ui-render st3 ctx))
  (check-equal? (screen-width scr3) 50)
  (check-equal? (screen-height scr3) 10))

(test-case "notice/help/config-diff panels render from state"
  (define cfg1
    (config-env-define-sh default-config-env '(greet who) '(sh-cmd "echo" who)))
  (define cfg2 (config-env-bind-shell-command cfg1 "greet-who" 'greet))
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:cfg cfg2 #:rows 16 #:cols 70))
  (define st1 (ui-notice st0 '("Done sleep 1")))
  (check-true (regexp-match? #rx"Done sleep 1"
                             (screen-text (ui-render st1 ctx))))
  (define st2 (ui-open-help st1))
  (check-true (ui-state-show-help? st2))
  (check-true (regexp-match? #rx"magicsh display surface"
                             (screen-text (ui-render st2 ctx))))
  (define diff (config-env-diff default-config-env cfg2))
  (define st3 (ui-open-config-diff st2 diff))
  (define text3 (screen-text (ui-render st3 ctx)))
  (check-true (regexp-match? #rx"config-env diff" text3))
  (check-true (regexp-match? #rx"added-defs.*greet" text3))
  (define st4 (ui-close-panels st3))
  (check-false (ui-state-show-help? st4))
  (check-false (ui-state-config-diff st4)))

(test-case "profile custom panels render through panel-ctx"
  (define profile
    (display-profile-overlay
     default-display-profile
     (display-profile
      (hash) (hash) (hash) (hash)
      (list (make-panel-spec
             'hello
             (placement-absolute 0 1 12 1 50)
             (λ (pctx)
               (plain-lines->screen '("PANEL-TEXT")
                                    (panel-ctx-width pctx)
                                    (panel-ctx-height pctx)))))
      (hash) (hash))))
  (define-values (st0 ctx _log)
    (make-test-ui profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define text (screen-text (ui-render st0 ctx)))
  (check-true (regexp-match? #rx"PANEL-TEXT" text)))

(test-case "display host presents screen diff via sink"
  (define port (open-output-string))
  (define host (default-display-host port))
  (define old (make-screen 4 1 (list '()) '() '()))
  (define new (make-screen 4 1 (list (list (make-run 0 "abc" #f))) '() '()))
  (present-screen! host old new 0 0)
  (check-true (regexp-match? #rx"abc" (get-output-string port))))
