#lang racket

;;; Tests for the D1 rich buoy/editor/repl surface wrapped in the new pure
;;; surface protocol and display-profile configuration.

(require rackunit
         racket/list
         racket/string
         (only-in tui mods no-mods)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/racket-context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/editor/commands.rkt"
         "../magicsh/editor/state.rkt"
         "../magicsh/editor/keymap.rkt"
         "../magicsh/ui/styled.rkt"
         "../magicsh/ui/geometry.rkt"
         "../magicsh/ui/op.rkt"
         "../magicsh/ui/workspace.rkt"
         "../magicsh/ui/buoy/state.rkt"
         "../magicsh/repl/state.rkt"
         "../magicsh/ui/display-profile.rkt"
         "../magicsh/ui/display-event.rkt"
         "../magicsh/ui/display-effect.rkt"
         "../magicsh/ui/surface.rkt"
         "../magicsh/ui/panels.rkt"
         "../magicsh/ui/buoy-surface.rkt"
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
                       #:config [cfg default-config-env])
  (make-surface-ctx cfg
                    (initial-runtime-env #:cwd "/work" #:env (hash "PATH" "/bin"))
                    (make-racket-context)
                    profile))

(define (state-input st)
  (editor-text (buoy-editor (repl-state-buoy (buoy-surface-state-repl st)))))

(define (state-mode st)
  (buoy-input-mode (repl-state-buoy (buoy-surface-state-repl st))))

(define (run-update surf st ev ctx)
  ((surface-update surf) st ev ctx))

(define (run-render surf st rows cols ctx)
  ((surface-render surf) st (surface-size rows cols) ctx))

(define (effects-have? effects pred)
  (ormap pred effects))

(test-case "rich buoy surface renders prompt and accepts editor input"
  (define profile default-display-profile)
  (define surf (make-buoy-surface #:profile profile))
  (define ctx (make-test-ctx #:profile profile))
  (define st0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
  (define scr (run-render surf st0 12 60 ctx))
  (check-equal? (screen-width scr) 60)
  (check-equal? (screen-height scr) 12)
  (check-equal? (plain-row scr 0) "$ ")
  (define-values (st1 fx1) (run-update surf st0 (key-press/spec "a") ctx))
  (check-equal? (state-input st1) "a")
  (check-true (pair? fx1))
  (check-equal? (plain-row (run-render surf st1 12 60 ctx) 0) "$ a")
  ;; workspace layout
  (define ws ((surface-layout surf) st1 (surface-size 12 60)))
  (check-equal? (workspace-terminal-rows ws) 12)
  (check-equal? (workspace-terminal-cols ws) 60))

(test-case "submit flow produces command/s-exp effects and reclaims input"
  (define profile default-display-profile)
  (define surf (make-buoy-surface #:profile profile))
  (define ctx (make-test-ctx #:profile profile))
  (define st0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
  (define-values (st1 fx-st1)
    (run-update surf st0 (text-input "echo hi") ctx))
  (check-equal? (state-input st1) "echo hi")
  (define-values (st2 fx2)
    (run-update surf st1 (key-press/spec "enter") ctx))
  (check-true (effects-have? fx2 (λ (fx)
                                   (and (run-command-effect? fx)
                                        (string=? (run-command-effect-source fx) "echo hi")
                                        (eq? (run-command-effect-mode fx) 'shell)))))
  (define-values (st3 fx3)
    (run-update surf st2 (command-finished-event 0) ctx))
  (check-true (effects-have? fx3 query-cursor-effect?))
  (define-values (st4 fx-st4)
    (run-update surf st3 (cursor-result-event #t 0 0) ctx))
  (check-equal? (state-input st4) "")
  ;; sexp unbalanced enter inserts newline instead of submit
  (define-values (st5 fx-st5) (run-update surf st0 (key-press/spec "C-t") ctx))
  (check-equal? (state-mode st5) 'sexp)
  (check-equal? (plain-row (run-render surf st5 12 60 ctx) 0)
                "magicsh(sexp)> ")
  (define-values (st6 fx-st6) (run-update surf st5 (text-input "(+ 1 2") ctx))
  (define-values (st7 fx7) (run-update surf st6 (key-press/spec "enter") ctx))
  (check-false (effects-have? fx7 run-sexp-effect?))
  (check-true (string-contains? (state-input st7) "\n"))
  ;; balanced sexp submits
  (define-values (st8 fx-st8)
    (run-update surf st0 (toggle-mode-event) ctx))
  (check-equal? (state-mode st8) 'sexp)
  (define-values (st9 fx-st9) (run-update surf st8 (text-input "(+ 1 2)") ctx))
  (define-values (st10 fx10) (run-update surf st9 (key-press/spec "enter") ctx))
  (check-true (effects-have? fx10 (λ (fx)
                                    (and (run-sexp-effect? fx)
                                         (string=? (run-sexp-effect-source fx) "(+ 1 2)"))))))

(test-case "shell incomplete input inserts continuation newline"
  (define profile default-display-profile)
  (define surf (make-buoy-surface #:profile profile))
  (define ctx (make-test-ctx #:profile profile))
  (define st0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
  (define-values (st1 fx-st1) (run-update surf st0 (text-input "echo \"abc") ctx))
  (define-values (st2 fx2) (run-update surf st1 (key-press/spec "enter") ctx))
  (check-false (effects-have? fx2 run-command-effect?))
  (check-true (string-contains? (state-input st2) "\n")))

(test-case "profile theme, keymap, and panels apply to rich surface"
  (define profile
    (display-profile-overlay
     default-display-profile
     (display-profile
      (hash 'prompt (make-face #:fg 'green))
      (hash)
      (hash
       'shell (compile-keymap
               (list (binding "C-k" command-toggle-input-mode))))
      (hash)
      (list (make-panel-spec
             'rich-panel
             (placement-absolute 0 5 14 1 50)
             (λ (pctx)
               (plain-lines->screen '("RICH-PANEL")
                                    (panel-ctx-width pctx)
                                    (panel-ctx-height pctx)))))
      (hash) (hash) (hash))))
  (define surf (make-buoy-surface #:profile profile))
  (define ctx (make-test-ctx #:profile profile))
  (define st0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
  ;; prompt theme face propagates to screen run face
  (define scr (run-render surf st0 12 60 ctx))
  (define first-face (run-face (car (screen-row scr 0))))
  (check-true (face? first-face))
  (check-equal? (face-fg first-face) 'green)
  ;; profile shell layer binding overrides/extends editor keymap
  (define-values (st1 fx-st1) (run-update surf st0 (key-press/spec "C-k") ctx))
  (check-equal? (state-mode st1) 'sexp)
  ;; profile panel rendered in rich surface
  (check-true (regexp-match? #rx"RICH-PANEL" (screen-text scr)))
  ;; config diff panel via custom event
  (define cfg1 (config-env-define-sh default-config-env '(greet who)
                                     '(sh-cmd "echo" who)))
  (define diff (config-env-diff default-config-env cfg1))
  (define-values (st2 fx-st2)
    (run-update surf st0 (custom-event 'set-config-diff diff) ctx))
  (define scr2 (run-render surf st2 16 70 ctx))
  (check-true (regexp-match? #rx"config-env diff" (screen-text scr2)))
  (check-true (regexp-match? #rx"added-defs" (screen-text scr2))))

(test-case "notice event and resize flow through rich surface"
  (define profile default-display-profile)
  (define surf (make-buoy-surface #:profile profile))
  (define ctx (make-test-ctx #:profile profile))
  (define st0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
  (define-values (st1 fx1)
    (run-update surf st0 (notice-event '("Done sleep 1")) ctx))
  (define notice-bytes
    (apply bytes-append
           (for/list ([fx (in-list fx1)] #:when (write-ops-effect? fx))
             (ops->bytes (write-ops-effect-ops fx)))))
  (check-true (regexp-match? #rx"Done sleep 1"
                             (bytes->string/utf-8 notice-bytes)))
  (define-values (st2 fx-st2)
    (run-update surf st1 (resize-event 16 70) ctx))
  (check-equal? (buoy-rows (repl-state-buoy (buoy-surface-state-repl st2))) 16)
  (check-equal? (buoy-cols (repl-state-buoy (buoy-surface-state-repl st2))) 70)
  (define scr (run-render surf st2 16 70 ctx))
  (check-equal? (screen-height scr) 16)
  (check-equal? (screen-width scr) 70))
