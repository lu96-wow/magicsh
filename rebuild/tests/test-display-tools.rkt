#lang racket

;;; Tests for D3 interactive display tools: colon commands, env/diff panel,
;;; help panel, mode/theme hot switch, snapshot import/export effects.

(require rackunit
         racket/file
         racket/list
         racket/port
         racket/string
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/racket-context.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/editor/state.rkt"
         "../magicsh/ui/styled.rkt"
         "../magicsh/ui/geometry.rkt"
         "../magicsh/ui/display-profile.rkt"
         "../magicsh/ui/theme.rkt"
         "../magicsh/ui/display-command.rkt"
         "../magicsh/ui/display-event.rkt"
         "../magicsh/ui/display-effect.rkt"
         "../magicsh/ui/surface.rkt"
         "../magicsh/ui/repl-surface.rkt"
         "../magicsh/ui/buoy/state.rkt"
         "../magicsh/repl/state.rkt"
         "../magicsh/ui/buoy-surface.rkt"
         "../magicsh/ui/display-host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/session.rkt"
         "../magicsh/app/effects.rkt")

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

(define (run-update surf st ev ctx)
  ((surface-update surf) st ev ctx))

(define (run-render surf st rows cols ctx)
  ((surface-render surf) st (surface-size rows cols) ctx))

(define (buoy-input st)
  (editor-text (buoy-editor (repl-state-buoy (buoy-surface-state-repl st)))))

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
  (check-true (pair? display-command-docs)))

(test-case "D0 surface colon commands: env/help/mode/close"
  (define cfg1
    (config-env-bind-shell-command
     (config-env-define-sh default-config-env '(greet who)
                           '(sh-cmd "echo" who))
     "greet-who" 'greet))
  (define ctx (make-test-ctx #:config cfg1))
  (define surf default-repl-surface)
  (define st0 (initial-repl-state #:input ":env" #:cursor 4))
  (define-values (st1 fx1)
    (run-update surf st0 (key-press/spec "enter") ctx))
  (check-equal? (repl-surface-state-input st1) "")
  (check-true (config-diff? (repl-surface-state-config-diff st1)))
  (define scr1 (run-render surf st1 16 70 ctx))
  (check-true (regexp-match? #rx"config-env diff" (screen-text scr1)))
  (check-true (regexp-match? #rx"added-defs.*greet" (screen-text scr1)))
  ;; :help
  (define-values (st2 fx-st2)
    (run-update surf (initial-repl-state #:input ":help" #:cursor 5)
                (key-press/spec "enter") ctx))
  (check-true (repl-surface-state-show-help? st2))
  (define scr2 (run-render surf st2 20 70 ctx))
  (check-true (regexp-match? #rx":snapshot-save" (screen-text scr2)))
  ;; :close
  (define-values (st3 fx-st3)
    (run-update surf st2 (key-press/spec "enter") ctx))
  ;; input is empty now; submit blank does not close; use :close explicitly
  (define-values (st3b fx-st3b)
    (run-update surf (initial-repl-state #:input ":close" #:cursor 6)
                (key-press/spec "enter") ctx))
  (check-false (repl-surface-state-show-help? st3b))
  ;; :mode sexp
  (define-values (st4 fx-st4)
    (run-update surf (initial-repl-state #:input ":mode sexp" #:cursor 10)
                (key-press/spec "enter") ctx))
  (check-equal? (repl-surface-state-mode st4) 'sexp)
  (check-true (repl-surface-state-locked? st4))
  (check-equal? (plain-row (run-render surf st4 8 60 ctx) 0)
                "magicsh(sexp)> "))

(test-case "D0 surface theme/snapshot colon effects"
  (define ctx (make-test-ctx))
  (define surf default-repl-surface)
  (define-values (_st1 fx1)
    (run-update surf (initial-repl-state #:input ":theme mono" #:cursor 11)
                (key-press/spec "enter") ctx))
  (define theme-fx (for/first ([fx (in-list fx1)]
                               #:when (set-display-profile-effect? fx))
                   fx))
  (check-true (set-display-profile-effect? theme-fx))
  (define p* (set-display-profile-effect-profile theme-fx))
  (check-true (face? (hash-ref (display-profile-theme p*) 'accent)))
  (define-values (_st2 fx2)
    (run-update surf (initial-repl-state #:input ":snapshot-save /tmp/x.snap"
                                         #:cursor 26)
                (key-press/spec "enter") ctx))
  (check-true (ormap save-config-snapshot-effect? fx2))
  (check-equal? (save-config-snapshot-effect-path
                 (for/first ([fx (in-list fx2)]
                             #:when (save-config-snapshot-effect? fx))
                   fx))
                "/tmp/x.snap")
  (define-values (_st3 fx3)
    (run-update surf (initial-repl-state #:input ":snapshot-load /tmp/x.snap"
                                         #:cursor 26)
                (key-press/spec "enter") ctx))
  (check-true (ormap load-config-snapshot-effect? fx3))
  ;; unknown command -> notice effect
  (define-values (st4 fx4)
    (run-update surf (initial-repl-state #:input ":bogus" #:cursor 6)
                (key-press/spec "enter") ctx))
  (check-equal? (repl-surface-state-input st4) "")
  (check-true (ormap notice-effect? fx4)))

(test-case "rich buoy surface colon commands: env/help/mode"
  (define cfg1
    (config-env-define-sh default-config-env '(greet who)
                          '(sh-cmd "echo" who)))
  (define ctx (make-test-ctx #:config cfg1))
  (define surf (make-buoy-surface #:profile default-display-profile))
  (define st0 (make-buoy-surface-state #:profile default-display-profile
                                       #:rows 14 #:cols 70))
  (define-values (st1 fx-st1)
    (run-update surf st0 (text-input ":env") ctx))
  (define-values (st2 fx2)
    (run-update surf st1 (key-press/spec "enter") ctx))
  (check-equal? (buoy-input st2) "")
  (check-true (config-diff? (buoy-surface-state-config-diff st2)))
  (check-true (ormap write-ops-effect? fx2))
  (define scr2 (run-render surf st2 16 70 ctx))
  (check-true (regexp-match? #rx"config-env diff" (screen-text scr2)))
  (check-true (regexp-match? #rx"added-defs.*greet" (screen-text scr2)))

  ;; :help
  (define-values (h1 fx-h1)
    (run-update surf st0 (text-input ":help") ctx))
  (define-values (h2 fxh)
    (run-update surf h1 (key-press/spec "enter") ctx))
  (check-true (buoy-surface-state-show-help? h2))
  (define scrh (run-render surf h2 18 70 ctx))
  (check-true (regexp-match? #rx"magicsh display surface" (screen-text scrh)))
  (check-true (regexp-match? #rx":snapshot-save" (screen-text scrh)))

  ;; :mode sexp
  (define-values (m1 fx-m1)
    (run-update surf st0 (text-input ":mode sexp") ctx))
  (define-values (m2 fx-m2)
    (run-update surf m1 (key-press/spec "enter") ctx))
  (check-equal? (buoy-input-mode (repl-state-buoy (buoy-surface-state-repl m2)))
                'sexp)
  (check-equal? (plain-row (run-render surf m2 12 70 ctx) 0)
                "magicsh(sexp)> "))

(test-case "rich buoy surface colon theme/snapshot effects"
  (define ctx (make-test-ctx))
  (define surf (make-buoy-surface #:profile default-display-profile))
  (define st0 (make-buoy-surface-state #:profile default-display-profile
                                       #:rows 14 #:cols 70))
  (define-values (t1 fx-t1)
    (run-update surf st0 (text-input ":theme bright") ctx))
  (define-values (t2 fxt)
    (run-update surf t1 (key-press/spec "enter") ctx))
  (define theme-fx
    (for/first ([fx (in-list fxt)] #:when (set-display-profile-effect? fx)) fx))
  (check-true (set-display-profile-effect? theme-fx))
  (check-equal? (face-fg
                 (hash-ref (display-profile-theme
                            (set-display-profile-effect-profile theme-fx))
                           'accent))
                (rgb 120 200 255))
  (define-values (s1 fx-s1)
    (run-update surf st0 (text-input ":snapshot-load /tmp/foo.snap") ctx))
  (define-values (_s2 fxs)
    (run-update surf s1 (key-press/spec "enter") ctx))
  (check-true (ormap load-config-snapshot-effect? fxs)))

(test-case "host effect interpreter save/load snapshot and theme hot-switch"
  (define tmp (path->string (make-temporary-file "magicsh-d3-~a" 'directory)))
  (define snap-path (build-path tmp "cfg.snap"))
  (dynamic-wind
    void
    (λ ()
      (define cfg1
        (config-env-bind-shell-command
         (config-env-define-sh default-config-env '(greet who)
                               '(sh-cmd "echo" who))
         "greet-who" 'greet))
      (define out (open-output-string))
      (define err (open-output-string))
      (define io (io-ports (open-input-string "") out err))
      (define sess0
        (make-session
         #:config-env cfg1
         #:runtime-env (initial-runtime-env #:cwd tmp
                                            #:env (hash "PATH" "/bin"))
         #:racket-context (make-racket-context)
         #:display-profile default-display-profile
         #:host (make-host (λ (_argv _env _cwd _io) 127))
         #:io io))
      (define surface default-repl-surface)
      (define state0 (initial-repl-state #:rows 10 #:cols 50))
      (define ops-port (open-output-string))
      (define dhost (default-display-host ops-port))
      (define runtime
        (make-ui-runtime
         #:run-command (λ (sess _source _mode) (values sess 0))
         #:run-sexp (λ (sess _source) (values sess 0 '()))
         #:write-ops (λ (ops) ((display-host-write-ops! dhost) ops))
         #:flush (λ () ((display-host-flush! dhost)))
         #:query-cursor (λ () (values #t 0 0))))
      ;; save config snapshot
      (define-values (st1 sess1 exit1 _w1)
        (interpret-ui-effects runtime surface state0 sess0
                              (list (save-config-snapshot-effect snap-path))))
      (check-false exit1)
      (check-true (file-exists? snap-path))
      (define loaded-cfg (config-env-from-snapshot
                          (sexpr->config-snapshot
                           (call-with-input-file snap-path read))))
      (check-true (config-env-has-def? loaded-cfg 'greet))
      (check-true (config-env-has-binding? loaded-cfg "greet-who"))
      ;; load snapshot into session with default config
      (define sess-default
        (struct-copy session sess0 [config-env default-config-env]))
      (define-values (st2 sess2 exit2 _w2)
        (interpret-ui-effects runtime surface state0 sess-default
                              (list (load-config-snapshot-effect snap-path))))
      (check-false exit2)
      (check-true (config-env-has-def? (session-config-env sess2) 'greet))
      (check-true (config-env-has-binding? (session-config-env sess2) "greet-who"))
      ;; load leaves runtime cwd untouched
      (check-equal? (runtime-env-cwd (session-runtime-env sess2)) tmp)
      ;; theme hot-switch effect updates session profile
      (define profile-mono
        (struct-copy display-profile default-display-profile
                     [theme (theme-preset 'mono)]))
      (define-values (st3 sess3 _exit3 _w3)
        (interpret-ui-effects runtime surface st2 sess2
                              (list (set-display-profile-effect profile-mono))))
      (check-equal? (face-attrs (hash-ref (display-profile-theme
                                          (session-display-profile sess3))
                                         'accent))
                    '(bold underline)))
    (λ () (delete-directory/files tmp))))
