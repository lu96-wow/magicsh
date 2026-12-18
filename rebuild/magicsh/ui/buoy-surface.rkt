#lang racket

;;; rebuild/magicsh/ui/buoy-surface.rkt
;;;
;;; D1 rich surface: wraps the ported editor/buoy/repl-state model behind the
;;; new pure surface protocol and display-profile configuration.

(require racket/list
         racket/string
         (prefix-in tui: tui)
         (prefix-in old-fx: "../repl/effects.rkt")
         (except-in "../repl/state.rkt" current-prompt-config)
         "../syntax/parser.rkt"
         "../env/default.rkt"
         "../env/snapshot.rkt"
         "../editor/commands.rkt"
         "../editor/keymap.rkt"
         "../editor/state.rkt"
         "../ui/buoy/state.rkt"
         "../ui/buoy/plans.rkt"
         "prompt.rkt"
         "styled.rkt"
         "geometry.rkt"
         "theme.rkt"
         "syntax-theme.rkt"
         "display-profile.rkt"
         "display-command.rkt"
         "display-event.rkt"
         "display-effect.rkt"
         "surface.rkt"
         "panels.rkt")

(provide
 (struct-out buoy-surface-state)
 make-buoy-surface-state
 make-buoy-surface
 default-buoy-surface
 buoy-surface-update
 buoy-surface-render
 buoy-surface-layout
 profile->prompt-config
 profile->keymap
 profile-role->face-override)

(struct buoy-surface-state
  (repl           ; old repl-state (editor/buoy)
   config-diff    ; #f | config-diff
   show-help?     ; boolean
   meta)
  #:transparent)

;; ── profile adapters ──────────────────────────────────────────────────

(define (resolve-profile-prompt profile mode)
  (define token (or (display-profile-prompt-ref profile mode #f)
                    (if (eq? mode 'sexp) 'default-sexp-prompt 'default-shell-prompt)))
  (define face (resolve-theme-face profile 'prompt))
  (cond
    [(symbol? token)
     (define text
       (case token
         [(default-shell-prompt) "$ "]
         [(default-sexp-prompt) "magicsh(sexp)> "]
         [else "$ "]))
     (styled-line-from-string text face)]
    [else
     (define line (prompt-spec->styled-line token))
     (if (styled-line-faces line)
         line
         (styled-line-fill (styled-line-from-string (styled-line-text line) #f)
                           0 (styled-line-length line) face))]))

(define (profile->prompt-config profile)
  (make-prompt-config
   #:shell-prompt (resolve-profile-prompt profile 'shell)
   #:sexp-prompt (resolve-profile-prompt profile 'sexp)))

(define (profile->keymap profile)
  (define layers (display-profile-keymap profile))
  (for/fold ([lkm default-layered-keymap])
            ([(layer km) (in-hash layers)])
    (cond
      [(keymap? km)
       (define existing (layered-keymap-layer lkm layer))
       (layered-keymap-set-layer lkm layer (keymap+ existing km))]
      [else lkm])))

(define (profile-role->face-override profile)
  (λ (role)
    (define raw (display-profile-theme-ref profile role #f))
    (cond
      [(face? raw) raw]
      [(and (symbol? raw) (not (eq? raw 'default)))
       (hash-ref default-theme raw #f)]
      [else #f])))

;; ── state / surface construction ──────────────────────────────────────

(define (make-buoy-surface-state
         #:profile [profile default-display-profile]
         #:rows [rows 24]
         #:cols [cols 80]
         #:config-diff [config-diff #f]
         #:show-help? [show-help? #f])
  (define pcfg (profile->prompt-config profile))
  (define km (profile->keymap profile))
  (parameterize ([current-prompt-config pcfg]
                 [current-default-keymap km])
    (define rs0 (make-repl-state rows cols 0 0))
    (define-values (rs1 _fx) (repl-start rs0))
    (buoy-surface-state rs1 config-diff show-help? (hash))))

(define (make-buoy-surface #:state [state #f]
                           #:profile [profile default-display-profile])
  (make-surface (or state (make-buoy-surface-state #:profile profile))
                buoy-surface-update
                buoy-surface-render
                buoy-surface-layout))


;; ── event / effect conversion ─────────────────────────────────────────

(define (event-kind-name ev)
  (cond
    [(key-press? ev) 'key-press]
    [(text-input? ev) 'text-input]
    [(resize-event? ev) 'resize]
    [(notice-event? ev) 'notice]
    [(submit-event? ev) 'submit]
    [(cancel-event? ev) 'cancel]
    [(toggle-mode-event? ev) 'toggle-mode]
    [(command-finished-event? ev) 'command-finished]
    [(cursor-result-event? ev) 'cursor-result]
    [(custom-event? ev) (custom-event-name ev)]
    [else 'unknown]))

(define (display-event->old ev)
  (cond
    [(key-press? ev) (tui:key-event (key-press-key ev) (key-press-mods ev))]
    [(text-input? ev)
     (tui:paste-event #"" (text-input-text ev))]
    [(resize-event? ev)
     (tui:resize-event (resize-event-rows ev) (resize-event-cols ev))]
    [(notice-event? ev)
     (old-fx:job-notice-event (notice-event-lines ev))]
    [(command-finished-event? ev)
     ;; Old repl-state uses #f to mean "return to editing / reclaim cursor";
     ;; non-#f would be an explicit shell exit code.
     (old-fx:command-finished-event #f)]
    [(cursor-result-event? ev)
     (old-fx:cursor-result-event (cursor-result-event-ok? ev)
                                 (cursor-result-event-row ev)
                                 (cursor-result-event-col ev))]
    [(submit-event? ev)
     (tui:key-event 'enter tui:no-mods)]
    [(cancel-event? ev)
     (tui:key-event #\c (tui:mods #t #f #f))]
    [(toggle-mode-event? ev)
     (tui:key-event #\t (tui:mods #t #f #f))]
    [else #f]))

(define (old-effect->new fx mode)
  (cond
    [(old-fx:write-ops-effect? fx)
     (list (write-ops-effect (old-fx:write-ops-effect-ops fx)))]
    [(old-fx:flush-effect? fx) (list (flush-effect))]
    [(old-fx:query-cursor-effect? fx) (list (query-cursor-effect))]
    [(old-fx:run-command-effect? fx)
     (list (run-command-effect (old-fx:run-command-effect-source fx) mode))]
    [(old-fx:run-sexp-effect? fx)
     (list (run-sexp-effect (old-fx:run-sexp-effect-source fx)))]
    [(old-fx:exit-effect? fx)
     (list (exit-effect (old-fx:exit-effect-code fx)))]
    [else '()]))

(define (convert-effects effects mode)
  (append* (map (λ (fx) (old-effect->new fx mode)) effects)))

(define (prepare-repl-state rs profile pcfg km)
  (define b (repl-state-buoy rs))
  (define ed (buoy-editor b))
  (define b* (buoy-set-editor b (editor-set-keymap ed km)))
  (struct-copy repl-state rs
               [buoy b*]
               [shell-prompt (prompt-config-shell-prompt pcfg)]))

;; ── colon display commands ────────────────────────────────────────────

(define (reset-buoy-repl-input wrapper)
  (define rs (buoy-surface-state-repl wrapper))
  (define b (repl-state-buoy rs))
  (struct-copy buoy-surface-state wrapper
               [repl (struct-copy repl-state rs
                                  [buoy (buoy-reset-input b)])]))

(define (buoy-state-set-mode wrapper mode pcfg)
  (define rs (buoy-surface-state-repl wrapper))
  (define b (repl-state-buoy rs))
  (define locked? (eq? mode 'sexp))
  (define prompt (if locked?
                     (prompt-config-sexp-prompt pcfg)
                     (prompt-config-shell-prompt pcfg)))
  (define b* (buoy-set-prompt (buoy-set-input-mode b mode locked?) prompt))
  (struct-copy buoy-surface-state wrapper
               [repl (struct-copy repl-state rs [buoy b*])]))

(define (render-buoy-ops state ctx)
  (define rs (buoy-surface-state-repl state))
  (define b0 (repl-state-buoy rs))
  (define rows (buoy-rows b0))
  (define cols (buoy-cols b0))
  (define profile (surface-ctx-profile ctx))
  (define specs (active-panel-specs state ctx))
  (define pctx (panel-ctx ctx state cols rows '()
                          (buoy-surface-state-config-diff state)))
  (define panels
    (for/list ([spec (in-list specs)])
      (panel-spec-> spec pctx rows cols)))
  (parameterize ([current-role->face-override
                  (profile-role->face-override profile)])
    (define-values (ops b*) (buoy-render-with-panels b0 panels))
    (values ops
            (struct-copy buoy-surface-state state
                         [repl (struct-copy repl-state rs [buoy b*])]))))

(define (handle-buoy-colon-command wrapper input ctx pcfg _km)
  (define-values (name args) (parse-colon-command input))
  (define profile (surface-ctx-profile ctx))
  (define base (reset-buoy-repl-input wrapper))
  (define (finish state* pending-effects)
    (define-values (ops state**)
      (if (null? pending-effects)
          ;; only need to repaint if the panel/input layout changed
          (render-buoy-ops state* ctx)
          (render-buoy-ops state* ctx)))
    (define fx
      (append (if (null? ops) '() (list (write-ops-effect ops)
                                        (flush-effect)))
              pending-effects))
    (values state** fx))
  (define (notice-state msg)
    (finish base (list (notice-effect (list msg)))))
  (case name
    [("env" "diff")
     (finish (struct-copy buoy-surface-state base
                          [config-diff
                           (config-env-diff default-config-env
                                            (surface-ctx-config-env ctx))]
                          [show-help? #f])
             '())]
    [("help")
     (finish (struct-copy buoy-surface-state base
                          [show-help? #t]
                          [config-diff #f])
             '())]
    [("close")
     (finish (struct-copy buoy-surface-state base
                          [show-help? #f]
                          [config-diff #f])
             '())]
    [("clear") (finish base '())]
    [("mode")
     (define which (and (pair? args) (car args)))
     (cond
       [(equal? which "shell")
        (finish (buoy-state-set-mode base 'shell pcfg) '())]
       [(equal? which "sexp")
        (finish (buoy-state-set-mode base 'sexp pcfg) '())]
       [else (notice-state "usage: :mode shell|sexp")])]
    [("theme")
     (define which (and (pair? args) (car args)))
     (define preset (and which (theme-preset (string->symbol which))))
     (cond
       [preset
        (define profile* (struct-copy display-profile profile [theme preset]))
        (finish base (list (set-display-profile-effect profile*)))]
       [else
        (notice-state
         (format "unknown theme: ~a (available: ~a)"
                 (or which "")
                 (string-join
                  (map symbol->string theme-preset-names) " ")))])]
    [("snapshot-save")
     (define path (string-join args " "))
     (if (string=? path "")
         (notice-state "usage: :snapshot-save FILE")
         (finish base (list (save-config-snapshot-effect path))))]
    [("snapshot-load")
     (define path (string-join args " "))
     (if (string=? path "")
         (notice-state "usage: :snapshot-load FILE")
         (finish base (list (load-config-snapshot-effect path))))]
    [else (notice-state (format "unknown display command: :~a" name))]))

;; ── update ────────────────────────────────────────────────────────────

(define (buoy-surface-update state ev ctx)
  (define profile (surface-ctx-profile ctx))
  (define pcfg (profile->prompt-config profile))
  (define km (profile->keymap profile))
  (define wrapper-state state)
  (define-values (wrapper* effects)
    (cond
      [(custom-event? ev)
       (define name (custom-event-name ev))
       (define payload (custom-event-payload ev))
       (case name
         [(set-config-diff)
          (values (struct-copy buoy-surface-state wrapper-state
                               [config-diff payload])
                  '())]
         [(open-help)
          (values (struct-copy buoy-surface-state wrapper-state
                               [show-help? #t])
                  '())]
         [(close-panel)
          (values (struct-copy buoy-surface-state wrapper-state
                               [config-diff #f]
                               [show-help? #f])
                  '())]
         [else (values wrapper-state '())])]
      [else
       (define rs-cur (buoy-surface-state-repl wrapper-state))
       (define cur-input
         (editor-text (buoy-editor (repl-state-buoy rs-cur))))
       (define colon-submit?
         (and (colon-command? cur-input)
              (or (submit-event? ev)
                  (and (key-press? ev)
                       (eq? (key-press-key ev) 'enter)
                       (not (tui:mods-ctrl? (key-press-mods ev)))
                       (not (tui:mods-alt? (key-press-mods ev)))))))
       (cond
         [colon-submit?
          (handle-buoy-colon-command wrapper-state cur-input ctx pcfg km)]
         [else
          (define old-ev (display-event->old ev))
          (cond
            [(not old-ev) (values wrapper-state '())]
            [else
             (define rs0 (prepare-repl-state (buoy-surface-state-repl wrapper-state)
                                             profile pcfg km))
             (define mode (buoy-input-mode (repl-state-buoy rs0)))
             (define-values (rs1 old-fx)
               (parameterize ([current-prompt-config pcfg]
                              [current-default-keymap km])
                 (repl-handle-event rs0 old-ev)))
             (values (struct-copy buoy-surface-state wrapper-state [repl rs1])
                     (convert-effects old-fx mode))])])]))
  ;; profile event handler extension point
  (define handler (display-profile-handler-ref profile (event-kind-name ev) #f))
  (cond
    [(procedure? handler)
     (define-values (s2 fx2) (handler wrapper* ev ctx))
     (values s2 (append effects fx2))]
    [else (values wrapper* effects)]))

;; ── render / layout ───────────────────────────────────────────────────

(define (repl-width-state state rows cols)
  (define rs (buoy-surface-state-repl state))
  (define b (repl-state-buoy rs))
  (cond
    [(and (= (buoy-rows b) rows) (= (buoy-cols b) cols))
     state]
    [else
     (struct-copy buoy-surface-state state
                  [repl (struct-copy repl-state rs
                                     [buoy (buoy-resize b rows cols)])])]))

(define (active-panel-specs state ctx)
  (define profile (surface-ctx-profile ctx))
  (append
   (display-profile-panels profile)
   (if (buoy-surface-state-show-help? state)
       (list (help-panel-spec))
       '())
   (if (buoy-surface-state-config-diff state)
       (list (config-diff-panel-spec))
       '())))

(define (buoy-surface-render state size ctx)
  (define rows (surface-size-rows size))
  (define cols (surface-size-cols size))
  (define state* (repl-width-state state rows cols))
  (define rs (buoy-surface-state-repl state*))
  (define b0 (repl-state-buoy rs))
  ;; Clear cached frame so buoy-render-with-panels builds the full screen
  ;; without relying on incremental old-frame diff state.
  (define b-clean (struct-copy buoy b0 [frame #f]))
  (define profile (surface-ctx-profile ctx))
  (define pctx (panel-ctx ctx state* cols rows '() (buoy-surface-state-config-diff state*)))
  (define specs (active-panel-specs state* ctx))
  (define panels
    (for/list ([spec (in-list specs)])
      (panel-spec-> spec pctx rows cols)))
  (parameterize ([current-role->face-override
                  (profile-role->face-override profile)])
    (define-values (_ops b*) (buoy-render-with-panels b-clean panels))
    (or (buoy-frame b*)
        (make-screen cols rows (make-vector rows '()) '() '()))))

(define (buoy-surface-layout state size)
  (define rows (surface-size-rows size))
  (define cols (surface-size-cols size))
  (define state* (repl-width-state state rows cols))
  (buoy-workspace (repl-state-buoy (buoy-surface-state-repl state*))))

(define default-buoy-surface (make-buoy-surface))
