#lang racket

;;; Tests for the rebuild display surface architecture.

(require rackunit
         racket/list
         racket/port
         racket/string
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/racket-context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/editor/command.rkt"
         "../magicsh/editor/keymap.rkt"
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
         "../magicsh/ui/display-event.rkt"
         "../magicsh/ui/display-effect.rkt"
         "../magicsh/ui/surface.rkt"
         "../magicsh/ui/repl-surface.rkt"
         "../magicsh/ui/panels.rkt"
         "../magicsh/ui/display-host.rkt"
         "../magicsh/render/sink.rkt")

(define (plain-row screen r)
  (define runs (sort (screen-row screen r) < #:key run-column))
  (define chars '())
  (define col 0)
  (for ([run (in-list runs)])
    (define gap (max 0 (- (run-column run) col)))
    (for ([_ (in-range gap)]) (set! chars (cons #\space chars)))
    (for ([ch (in-string (run-text run))]) (set! chars (cons ch chars)))
    (set! col (+ (run-column run) (run-length run))))
  (list->string (reverse chars)))

(define (screen-text screen)
  (string-join (for/list ([r (in-range (screen-height screen))])
                 (plain-row screen r))
               "\n"))

(define (make-test-ctx #:profile [profile default-display-profile]
                       #:config [cfg default-config-env]
                       #:cwd [cwd "/work"])
  (make-surface-ctx cfg
                    (initial-runtime-env #:cwd cwd #:env (hash "PATH" "/bin"))
                    (make-racket-context)
                    profile))

(define (run-update surf state ev ctx)
  ((surface-update surf) state ev ctx))

(define (run-render surf state rows cols ctx)
  ((surface-render surf) state (surface-size rows cols) ctx))

(test-case "pure rendering primitives and ANSI sink"
  (define sl (styled-line-append (styled-line-from-string "ab")
                                 (styled-line-from-string "cd")))
  (check-equal? (styled-line->string sl) "abcd")
  (define bytes (ops->bytes (list (op-styled-text "hi" (make-face #:fg 'red))
                                  (op-newline))))
  (check-true (regexp-match? #rx"\033\\[" (bytes->string/utf-8 bytes)))
  (define screen (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (plain-row screen 0) "ok")
  (define same (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (render-frame-ops screen same 0 0) '())
  (define changed (make-screen 4 1 (list (list (make-run 0 "hi" #f))) '() '()))
  (check-true (pair? (render-frame-ops screen changed 0 0)))
  ;; viewport wrap/projection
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
                      '() (hash) (hash) (hash))))
  (check-true (face? (resolve-theme-face profile 'accent)))
  (check-equal? (face-fg (resolve-theme-face profile 'accent)) 'green)
  (check-equal? (face-fg (resolve-theme-face profile 'prompt)) 'blue)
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

(test-case "display-profile keymap overlay merges layers"
  (define base
    (display-profile-overlay
     default-display-profile
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F1" (make-command 'help (λ () (void)))))))
                      (hash) '() (hash) (hash) (hash))))
  (define over
    (display-profile-overlay
     base
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F2" (make-command 'other (λ () (void)))))))
                      (hash) '() (hash) (hash) (hash))))
  (define lkm (repl-keymap over))
  (define (lookup spec)
    (define-values (k m) (parse-key-spec spec))
    (define c (keymap-lookup lkm k m '(shell editor global)))
    (and c (command-name c)))
  (check-equal? (lookup "F1") 'help)
  (check-equal? (lookup "F2") 'other)
  (check-equal? (lookup "enter") 'submit))

(test-case "default repl surface render/update/layout"
  (define surf default-repl-surface)
  (define ctx (make-test-ctx))
  (define state0 (initial-repl-state))
  (define scr (run-render surf state0 8 40 ctx))
  (check-equal? (screen-width scr) 40)
  (check-equal? (screen-height scr) 8)
  (check-equal? (plain-row scr 0) "$ ")
  (define cur (screen-primary-cursor scr))
  (check-true (cursor? cur))
  (check-equal? (cursor-row cur) 0)
  (check-equal? (cursor-column cur) 2)

  (define-values (s1 fx1)
    (run-update surf state0 (key-press/spec "a") ctx))
  (check-equal? (repl-surface-state-input s1) "a")
  (check-equal? fx1 '())
  (check-equal? (plain-row (run-render surf s1 8 40 ctx) 0) "$ a")

  (define-values (s2 fx-bs)
    (run-update surf s1 (key-press/spec "backspace") ctx))
  (check-equal? (repl-surface-state-input s2) "")

  (define state-cmd (initial-repl-state #:input "echo hi" #:cursor 7))
  (define-values (s3 fx3)
    (run-update surf state-cmd (key-press/spec "enter") ctx))
  (check-equal? (repl-surface-state-input s3) "")
  (check-true (repl-surface-state-running? s3))
  (check-equal? (length fx3) 1)
  (check-true (run-command-effect? (car fx3)))
  (check-equal? (run-command-effect-source (car fx3)) "echo hi")
  (check-equal? (run-command-effect-mode (car fx3)) 'shell)

  (define-values (s4 fx4)
    (run-update surf s3 (command-finished-event 0) ctx))
  (check-false (repl-surface-state-running? s4))
  (check-equal? (length fx4) 1)
  (check-true (query-cursor-effect? (car fx4)))

  ;; shell incomplete input does not submit
  (define state-inc (initial-repl-state #:input "echo \"abc" #:cursor 9))
  (define-values (_sinc fxinc)
    (run-update surf state-inc (key-press/spec "enter") ctx))
  (check-equal? fxinc '())

  ;; Ctrl+T toggles to locked sexp mode; balanced s-exp submits
  (define-values (s5 fx-t)
    (run-update surf state0 (key-press/spec "C-t") ctx))
  (check-equal? (repl-surface-state-mode s5) 'sexp)
  (check-true (repl-surface-state-locked? s5))
  (check-equal? (plain-row (run-render surf s5 8 60 ctx) 0) "magicsh(sexp)> ")
  (define state-sexp (initial-repl-state #:mode 'sexp #:input "(+ 1 2)" #:cursor 7))
  (define-values (s6 fx6)
    (run-update surf state-sexp (key-press/spec "enter") ctx))
  (check-equal? (length fx6) 1)
  (check-true (run-sexp-effect? (car fx6)))
  (check-equal? (run-sexp-effect-source (car fx6)) "(+ 1 2)")
  (define state-bad (initial-repl-state #:mode 'sexp #:input "(+ 1" #:cursor 4))
  (define-values (_sb fxb)
    (run-update surf state-bad (key-press/spec "enter") ctx))
  (check-equal? fxb '())

  ;; resize + layout
  (define-values (s7 fx-resize) (run-update surf state0 (resize-event 12 50) ctx))
  (check-equal? (repl-surface-state-rows s7) 12)
  (check-equal? (repl-surface-state-cols s7) 50)
  (define ws ((surface-layout surf) s7 (surface-size 12 50)))
  (check-equal? (workspace-terminal-rows ws) 12)
  (check-equal? (workspace-terminal-cols ws) 50))

(test-case "profile commands, handlers, and custom panels"
  (define custom-profile
    (display-profile-overlay
     default-display-profile
     (display-profile
      (hash) (hash) (hash) (hash)
      (list (make-panel-spec
             'hello
             (placement-absolute 0 0 12 1 50)
             (λ (pctx)
               (plain-lines->screen '("PANEL-TEXT")
                                    (panel-ctx-width pctx)
                                    (panel-ctx-height pctx)))))
      (hash 'submit
            (λ (state ev ctx)
              (values state (list (notice-effect '("custom-submit"))))))
      (hash 'my-event
            (λ (state ev ctx)
              (values (initial-repl-state #:rows (repl-surface-state-rows state)
                                          #:cols (repl-surface-state-cols state)
                                          #:input "handled"
                                          #:cursor 7)
                      '())))
      (hash))))
  (define surf default-repl-surface)
  (define ctx (make-test-ctx #:profile custom-profile))
  ;; custom submit command overrides built-in
  (define state-cmd (initial-repl-state #:input "echo hi" #:cursor 7))
  (define-values (_s-custom fx-custom)
    (run-update surf state-cmd (key-press/spec "enter") ctx))
  (check-equal? (length fx-custom) 1)
  (check-true (notice-effect? (car fx-custom)))
  (check-equal? (notice-effect-lines (car fx-custom)) '("custom-submit"))
  ;; custom event handler
  (define-values (s2 fx-ev)
    (run-update surf (initial-repl-state) (custom-event 'my-event 'ignored) ctx))
  (check-equal? (repl-surface-state-input s2) "handled")
  ;; custom panel rendered into screen
  (define scr (run-render surf (initial-repl-state) 8 40 ctx))
  (check-true (regexp-match? #rx"PANEL-TEXT" (screen-text scr))))

(test-case "notice/help/config-diff panels"
  (define surf default-repl-surface)
  (define ctx (make-test-ctx))
  ;; notice event -> rendered notice panel
  (define-values (s1 fx-n)
    (run-update surf (initial-repl-state) (notice-event '("Done sleep 1")) ctx))
  (check-equal? (repl-surface-state-notice-lines s1) '("Done sleep 1"))
  (define scr1 (run-render surf s1 12 50 ctx))
  (check-true (regexp-match? #rx"Done sleep 1" (screen-text scr1)))
  ;; help panel via command
  (define-values (s2 fx-help)
    (run-update surf (initial-repl-state) (custom-event 'open-help '()) ctx))
  (check-true (repl-surface-state-show-help? s2))
  (define scr2 (run-render surf s2 16 60 ctx))
  (check-true (regexp-match? #rx"magicsh display surface" (screen-text scr2)))
  ;; config diff panel via pure diff->lines and custom event
  (define cfg1 (config-env-define-sh default-config-env '(greet who)
                                     '(sh-cmd "echo" who)))
  (define cfg2 (config-env-bind-shell-command cfg1 "greet-who" 'greet))
  (define diff (config-env-diff default-config-env cfg2))
  (define lines (config-diff->lines diff))
  (check-true (ormap (λ (l) (regexp-match? #rx"added-defs.*greet" l)) lines))
  (check-true (ormap (λ (l) (regexp-match? #rx"added-bindings.*greet-who" l)) lines))
  (define-values (s3 fx-diff)
    (run-update surf (initial-repl-state) (custom-event 'set-config-diff diff) ctx))
  (define scr3 (run-render surf s3 16 70 ctx))
  (check-true (regexp-match? #rx"config-env diff" (screen-text scr3)))
  (check-true (regexp-match? #rx"added-defs" (screen-text scr3)))
  ;; captured config diff panel spec
  (define p scr3)
  (check-true (screen? p)))

(test-case "display host interprets effects and serializes ops"
  (define port (open-output-string))
  (define host (default-display-host port))
  (define-values (events pending)
    (interpret-display-effects
     host
     (list (write-ops-effect (list (op-text "hi") (op-newline)))
           (flush-effect)
           (query-cursor-effect)
           (run-command-effect "ls" 'shell)
           (exit-effect 0))))
  (check-equal? (get-output-string port) "hi\r\n")
  (check-equal? (length events) 1)
  (check-true (cursor-result-event? (car events)))
  (check-false (cursor-result-event-ok? (car events)))
  (check-equal? (length pending) 2)
  (check-true (run-command-effect? (car pending)))
  (check-true (exit-effect? (cadr pending)))

  (define host2
    (make-display-host (λ (ops) (void))
                       (λ () (void))
                       (λ () (values #t 3 4))))
  (define-values (events2 pending2)
    (interpret-display-effects host2 (list (query-cursor-effect))))
  (check-equal? (length events2) 1)
  (check-equal? (cursor-result-event-row (car events2)) 3)
  (check-equal? (cursor-result-event-col (car events2)) 4)
  (check-true (cursor-result-event-ok? (car events2)))

  ;; screen diff -> ops -> sink bytes
  (define port2 (open-output-string))
  (define host3 (default-display-host port2))
  (define old (make-screen 4 1 (list '()) '() '()))
  (define new (make-screen 4 1 (list (list (make-run 0 "abc" #f))) '() '()))
  (present-screen! host3 old new 0 0)
  (check-true (regexp-match? #rx"abc" (get-output-string port2))))
