#lang racket

;;; magicsh/ui/core/controller.rkt
;;;
;;; Domain API for the default REPL UI.  State is immutable; capability
;;; functions (run command/repl, cursor query, terminal commit/scroll, snapshot
;;; IO) are injected through ui-context.  Actions return
;;;
;;;   (values state' context' exit-code-or-#f)
;;;
;;; There is no generic event/effect ADT or interpreter loop here.
;;;
;;; Input is focus-bound: ui-handle-key resolves the focused window and
;;; dispatches through that window kind's keymap layers.  When the completion
;;; document is open it also owns navigation/accept/close keys while focus
;;; stays in the input window (matching edit-tui's completion key owner).

(require racket/list
         racket/string
         (prefix-in tui: tui)
         "../../settings.rkt"
         "../../env/config.rkt"
         "../../env/snapshot.rkt"
         "../../exec/computation.rkt"
         "../../exec/env-ops.rkt"
         "../../repl/value.rkt"
         "../../session.rkt"
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../../editor/keymap.rkt"
         "../../editor/command.rkt"
         "../../editor/commands.rkt"
         "../../editor/dispatch.rkt"
         "../../editor/edit.rkt"
         "../../editor/repl-scan.rkt"
         "../../syntax/parser.rkt"
         "state.rkt"
         "history.rkt"
         "context.rkt"
         "input-mode.rkt"
         "../profile/profile-view.rkt"
         "../profile/display-profile.rkt"
         "prompt-sync.rkt"
         "../render/theme.rkt"
         "input-view.rkt"
         "../render/geometry.rkt"
         "window.rkt"
         "stack.rkt"
         "focus.rkt"
         "../apps/completion.rkt"
         "../apps/docs.rkt"
         "../apps/notices.rkt")

(provide
 make-default-ui-state
 ui-submit-plan
 ui-handle-key
 ui-handle-paste
 ui-completion-timer
 ui-submit
 ui-cancel
 ui-toggle-mode
 ui-notice
 ui-resize
 ui-clear-notices
 ui-save-snapshot
 ui-load-snapshot
 ui-set-settings
 ui-set-theme
 ui-focus-window
 ui-focus-cycle
 ui-close-window)

;; ── initial state / prompt sync ───────────────────────────────────────

(define (make-default-ui-state profile
                               #:session session
                               #:rows [rows 24]
                               #:cols [cols 80]
                               #:reserve [reserve 0]
                               #:anchor-row [anchor-row 0]
                               #:anchor-col [anchor-col 0]
                               #:cwd [cwd (current-directory)]
                               #:theme [theme #f]
                               #:settings [settings default-settings])
  (define active-theme (or theme (resolve-theme profile)))
  (define editor
    (editor-set-keymap (default-editor) (profile->keymap profile)))
  (define prompt
    (profile-prompt-line
     profile
     (prompt-context-for-session session 'shell cwd)
     active-theme))
  (define iv (make-input-view
              #:editor editor
              #:prompt-line prompt
              #:mode 'shell
              #:locked? #f
              #:rows rows #:cols cols #:reserve reserve
              #:anchor-row anchor-row #:anchor-col anchor-col
              #:face-override (theme-face-override active-theme)))
  (ui-state-install-notices
   (ui-state-install-docs
    (ui-state-install-completion
     (make-ui-state iv #f active-theme #f (ui-history-empty)
                    #:settings settings)))))

(define (reset-input-for-prompt st ctx)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define iv* (input-view-reset iv))
  (define iv** (if (input-view-locked? iv*)
                   iv*
                   (input-view-set-mode iv* 'shell #f)))
  ;; Cancel/submit ends browsing; entries stay available for later recall.
  (define st0
    (ui-state-set-history st (ui-history-reset-browse (ui-state-history st) mode)))
  (define st1 (ui-completion-close st0))
  (ui-sync-input-prompt (ui-state-set-input st1 iv**) ctx))

(define (repl-editor-ready? ed)
  (define src (editor-text ed))
  (define scan (scan-repl-text src))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (and (repl-scan-complete? scan)
       (selection-empty? sel)
       (cursor-at-document-end? src (cons (point-line p) (point-column p)))))

;; ── pure mode / state helpers ─────────────────────────────────────────

(define (ui-notice st lines [ctx #f])
  (define st1
    (ui-state-set-notices st
                          (append (ui-state-notices st) lines)))
  ;; When a context is available, opening/growing the notices dock uses the
  ;; same physical scroll-up + anchor stabilization path as docs/completion.
  (if ctx
      (maybe-scroll-up! (ui-context-capabilities ctx) st st1)
      st1))

(define (ui-resize st rows cols)
  (ui-state-resize st rows cols))

(define (ui-clear-notices st)
  (ui-state-clear-notices st))

;; Snapshot file capabilities are exposed as domain actions so callers/tests
;; can save/load without going through the keymap.  Failures are reported in
;; the notices window and the session is unchanged on error.
(define (snapshot-capability-notice suggestion)
  (cond
    [(and suggestion (string? suggestion) (positive? (string-length suggestion)))
     (list suggestion)]
    [else '()]))

(define (ui-save-snapshot st ctx path)
  (define caps (ui-context-capabilities ctx))
  (define-values (sess* notice)
    ((ui-capabilities-save-snapshot! caps) (ui-context-session ctx) path))
  (define ctx* (ui-context-with-session ctx sess*))
  (define lines (snapshot-capability-notice notice))
  (values (if (null? lines) st (ui-notice st lines ctx*)) ctx* #f))

(define (ui-load-snapshot st ctx path)
  (define caps (ui-context-capabilities ctx))
  (define-values (sess* notice)
    ((ui-capabilities-load-snapshot! caps) (ui-context-session ctx) path))
  (define ctx* (ui-context-with-session ctx sess*))
  (define lines (snapshot-capability-notice notice))
  (values (if (null? lines) st (ui-notice st lines ctx*)) ctx* #f))

(define (ui-cancel st ctx)
  (values (reset-input-for-prompt st ctx) ctx #f))

(define (ui-toggle-mode st ctx)
  (define st1 (ui-completion-close (ui-state-toggle-mode st)))
  (values (ui-sync-input-prompt st1 ctx) ctx #f))

(define (ui-set-theme st ctx theme)
  (values (ui-state-with-theme st ctx theme) ctx #f))

;; Apply centralized app settings at runtime.  Disabled features are closed
;; immediately; enabling only allows future interactions (no surprise popups).
(define (ui-set-settings st ctx settings)
  (unless (app-settings? settings)
    (error 'ui-set-settings "expected app-settings, got: ~s" settings))
  (define st0 (ui-state-with-settings st settings))
  (define cs (app-settings-completion settings))
  (define ds (app-settings-docs settings))
  (define st1 (if (completion-settings-enabled? cs)
                  st0
                  (ui-completion-close st0)))
  (define st2 (if (docs-settings-enabled? ds)
                  st1
                  (ui-docs-close st1)))
  (values st2 ctx #f))

;; ── focus actions ─────────────────────────────────────────────────────

(define (completion-selected-candidate st)
  (define cs (ui-state-completion st))
  (and (completion-state-open? cs)
       (let ([cands (completion-state-candidates cs)])
         (and (pair? cands)
              (list-ref cands
                        (min (completion-state-index cs)
                             (sub1 (length cands))))))))

;; Completion links to the docs window when it is already open: changing the
;; selected candidate follows it in 'follow mode (locked docs stay put, failed
;; lookups show that candidate's own diagnostic).  Never auto-opens docs.
(define (sync-docs-with-completion st ctx)
  (define dset (app-settings-docs (ui-state-settings st)))
  (cond
    [(not (docs-settings-enabled? dset)) st]
    [(not (docs-settings-follow-completion? dset)) st]
    [(not (ui-docs-open? st)) st]
    [else
     (define cand (completion-selected-candidate st))
     (if cand (ui-docs-query-name st ctx cand 'follow) st)]))

;; Moving focus between windows preserves visible bottom windows such as the
;; completion menu.  Key ownership still follows focus: completion only owns
;; navigation/accept keys while focus is on input or the completion window.
(define (ui-focus-window st ctx id)
  (values (ui-state-set-focus st id) ctx #f))

(define (ui-focus-cycle st ctx [step 1])
  (define layout (ui-state-layout st))
  (define to (focus-cycle (ui-state-stack st) layout step))
  (cond
    [(not to) (values st ctx #f)]
    [else
     (values (ui-state-set-focus st to) ctx #f)]))

;; ── generic window close ──────────────────────────────────────────────

;; Topmost visible bottom window in stack order (same order as focus).
(define (topmost-visible-window-id st)
  (define stack (ui-state-stack st))
  (define layout (ui-state-layout st))
  (for/first ([w (in-list (bottom-stack-visible-windows stack))]
              #:when (bottom-layout-window-rect layout (window-id w)))
    (window-id w)))

;; Close target: the focused bottom window, otherwise the topmost visible one
;; (so C-w d works directly from the input line too).
(define (close-window-target st explicit-id)
  (cond
    [explicit-id explicit-id]
    [(not (eq? (ui-state-focus-id st) 'input)) (ui-state-focus-id st)]
    [else (topmost-visible-window-id st)]))

;; Generic close dispatch by window kind.  Application windows close through
;; their own state APIs (preserving history/rebuildability); any other window
;; is removed from the stack outright.
(define (ui-close-window st ctx [explicit-id #f])
  (define target (close-window-target st explicit-id))
  (cond
    [(not target) (values st ctx #f)]
    [else
     (define w (bottom-stack-ref (ui-state-stack st) target))
     (cond
       [(not w) (values st ctx #f)]
       [else
        (define kind (window-kind w))
        (define st*
          (case kind
            [(completion) (ui-completion-close st)]
            [(docs) (ui-docs-close st)]
            [(notices) (ui-notices-close st)]
            [else (ui-state-remove-window st target)]))
        (values st* ctx #f)])]))

;; ── key / paste dispatch ──────────────────────────────────────────────

(define (builtin-ui-command name)
  (case name
    [(clear-notices)
     (λ (st ctx _arg) (values (ui-clear-notices st) ctx #f))]
    [(close-window)
     (λ (st ctx _arg) (ui-close-window st ctx))]
    [(completion-up)
     (λ (st ctx _arg)
       (values (sync-docs-with-completion (ui-completion-move st -1) ctx)
               ctx #f))]
    [(completion-down)
     (λ (st ctx _arg)
       (values (sync-docs-with-completion (ui-completion-move st 1) ctx)
               ctx #f))]
    [(completion-next)
     (λ (st ctx _arg)
       (values (sync-docs-with-completion (ui-completion-move st 1) ctx)
               ctx #f))]
    [(completion-accept)
     (λ (st ctx _arg) (values (ui-completion-accept st) ctx #f))]
    [(completion-close)
     (λ (st ctx _arg) (values (ui-completion-close st) ctx #f))]
    [(focus-next)
     (λ (st ctx _arg) (ui-focus-cycle st ctx 1))]
    [(focus-prev)
     (λ (st ctx _arg) (ui-focus-cycle st ctx -1))]
    [(focus-completion)
     (λ (st ctx _arg)
       (define st* (ui-completion-open-and-focus st ctx))
       (define st1 (sync-docs-with-completion st* ctx))
       (define st2 (maybe-scroll-up! (ui-context-capabilities ctx) st st1))
       (values st2 ctx #f))]
    [(toggle-docs)
     (λ (st ctx _arg)
       (define dset (app-settings-docs (ui-state-settings st)))
       (cond
         [(not (docs-settings-enabled? dset)) (values st ctx #f)]
         [else
          ;; C-d toggles the docs window.  Other bottom windows (including
          ;; transient completion) stay visible and keep their focus; the
          ;; docs window stacks above completion.
          (define st* (ui-docs-toggle st))
          (define st** (maybe-scroll-up! (ui-context-capabilities ctx)
                                         st st*))
          (values st** ctx #f)]))]
    [(query-docs)
     (λ (st ctx _arg)
       (define dset (app-settings-docs (ui-state-settings st)))
       (cond
         [(not (docs-settings-enabled? dset)) (values st ctx #f)]
         [else
          ;; C-x d queries the word/prefix under the input cursor, even when
          ;; completion is open: the prefix being looked up may not be one of
          ;; the completion candidates.  Docs replaces completion's transient
          ;; key ownership afterwards.
          (define st0 (ui-completion-close st))
          (define st* (ui-docs-query st0 ctx 'manual))
          (define st** (maybe-scroll-up! (ui-context-capabilities ctx)
                                         st st*))
          (values st** ctx #f)]))]
    [(docs-close)
     (λ (st ctx _arg) (values (ui-docs-close st) ctx #f))]
    [(docs-history-prev)
     (λ (st ctx _arg) (values (ui-docs-history-step st -1) ctx #f))]
    [(docs-history-next)
     (λ (st ctx _arg) (values (ui-docs-history-step st 1) ctx #f))]
    [(docs-toggle-lock)
     (λ (st ctx _arg) (values (ui-docs-toggle-lock st) ctx #f))]
    [(notices-close)
     (λ (st ctx _arg) (values (ui-notices-close st) ctx #f))]
    [else #f]))

(define (resolve-ui-command name ctx)
  (define profile (ui-context-profile ctx))
  (define override (display-profile-command-ref profile name #f))
  (if (procedure? override)
      override
      (builtin-ui-command name)))

(define (refresh-completion-now st ctx)
  (define st1 (sync-docs-with-completion (ui-completion-refresh st ctx) ctx))
  (maybe-scroll-up! (ui-context-capabilities ctx) st st1))

;; After a text change: shell completion closes until Tab; repl completion
;; hides the old menu and schedules a debounced auto-open.
(define (completion-after-edit st ctx text-changed?)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (cond
    [(or (not text-changed?) (eq? mode 'shell))
     (ui-completion-close st)]
    [else
     (ui-completion-schedule-auto st ctx)]))

(define (end-history-browse st mode)
  (if (ui-history-browsing? (ui-state-history st) mode)
      (ui-state-set-history
       st (ui-history-reset-browse (ui-state-history st) mode))
      st))

(define (handle-editor-transition st ctx tr)
  (define old-iv (ui-state-input st))
  (define old-mode (input-view-mode old-iv))
  (define old-ed (input-view-editor old-iv))
  (define old-doc (editor-document old-ed))
  (define ed* (transition-state tr))
  (define outcome (transition-outcome tr))
  (define text-changed? (not (equal? old-doc (editor-document ed*))))
  (define state0
    (end-history-browse
     (ui-state-set-input st (input-view-set-editor (ui-state-input st) ed*))
     old-mode))
  (define state1
    (derive-auto-mode state0 old-doc (editor-document ed*) outcome ctx))
  (cond
    [(eq? outcome 'submit) (ui-submit state1 ctx)]
    [(eq? outcome 'cancel) (ui-cancel state1 ctx)]
    [(eq? outcome 'toggle-input-mode) (ui-toggle-mode state1 ctx)]
    [else
     ;; Update completion before comparing scroll-origin: opening/growing the
     ;; bottom dock shrinks the input window and can push the input upward.
     (define state2
       (sync-docs-with-completion
        (completion-after-edit state1 ctx text-changed?) ctx))
     (define state3
       (maybe-scroll-up! (ui-context-capabilities ctx) st state2))
     (values state3 ctx #f)]))

;; Session history navigation: Up on the first document line recalls older
;; entries; Down on the last line steps forward while browsing.  Elsewhere up/
;; down keep normal cursor motion inside multi-line input.
(define (history-key-action st kind mode key mods)
  (and (eq? kind 'input)
       (memq key '(up down))
       (not (tui:mods-ctrl? mods))
       (not (tui:mods-alt? mods))
       (not (tui:mods-shift? mods))
       (let* ([iv (ui-state-input st)]
              [ed (input-view-editor iv)]
              [p (selection-point (editor-primary ed))]
              [line (point-line p)]
              [last-line (sub1 (input-view-document-count iv))])
         (case key
           [(up)
            (and (= line 0)
                 (pair? (ui-history-entries (ui-state-history st) mode))
                 'prev)]
           [(down)
            (and (= line last-line)
                 (ui-history-browsing? (ui-state-history st) mode)
                 'next)]
           [else #f]))))

(define (recall-history st ctx mode action)
  (define iv (ui-state-input st))
  (define cur (input-view-text iv))
  (define-values (h* text)
    (case action
      [(prev) (ui-history-prev (ui-state-history st) mode cur)]
      [else (ui-history-next (ui-state-history st) mode cur)]))
  (define st0 (ui-state-set-history st h*))
  (define st1
    (cond
      [(not text) st0]
      [else
       (define iv* (input-view-set-text (ui-state-input st0) text))
       (ui-state-set-input st0 iv*)]))
  (maybe-scroll-up! (ui-context-capabilities ctx) st st1))

(define (keymap-layers-for-focus kind mode)
  (case kind
    [(completion) '(completion global)]
    [(docs) '(docs global)]
    [(notices) '(notices global)]
    [(input) (list mode 'editor 'global)]
    [else '(global)]))

;; Core bottom-window key behavior is view-only: applications own editing and
;; business keys.  Up/Down/PgUp/PgDn scroll vertically, Left/Right horizontally.
(define (scroll-bottom-window st id key)
  (define layout (ui-state-layout st))
  (define w (bottom-stack-ref (ui-state-stack st) id))
  (define outer (and w (bottom-layout-window-rect layout id)))
  (cond
    [(or (not w) (not outer)) st]
    [else
     (define inner (window-content-rect w outer))
     (define ih (max 1 (rect-h inner)))
     (define delta
       (case key
         [(up) (list -1 0)]
         [(down) (list 1 0)]
         [(pageup) (list (- ih) 0)]
         [(pagedown) (list ih 0)]
         [(left) (list 0 -1)]
         [(right) (list 0 1)]
         [else #f]))
     (cond
       [(not delta) st]
       [else
        (ui-state-update-window
         st id
         (λ (win)
           (window-clamp-view
            (window-scroll win (car delta) (cadr delta)) ih)))])]))

(define (handle-focused-key st ctx key mods)
  (define profile (ui-context-profile ctx))
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define focus-id (ui-state-focus-id st))
  (define fw (ui-state-focus-window st))
  (define kind (if (eq? focus-id 'input)
                   'input
                   (and fw (window-kind fw))))
  ;; Keep completion navigation bound while its document is open in the input
  ;; window too (edit-tui completion key-owner behavior).
  (define comp-key-cmd (ui-completion-key-command key mods))
  (define comp-cmd
    (and comp-key-cmd
         (or (eq? kind 'input) (eq? kind 'completion))
         comp-key-cmd))
  (cond
    [(and comp-cmd (ui-completion-open? st))
     (define handler (resolve-ui-command comp-cmd ctx))
     (if handler
         (handler st ctx (cons key mods))
         (values st ctx #f))]
    ;; Shell completion appears only on explicit Tab when closed.  Tab does not
    ;; insert indentation in shell mode; it opens completion at the cursor.
    [(and (eq? kind 'input)
          (eq? key 'tab)
          (not (tui:mods-ctrl? mods))
          (not (tui:mods-alt? mods))
          (not (tui:mods-shift? mods))
          (eq? mode 'shell)
          (not (ui-completion-open? st)))
     (values (refresh-completion-now st ctx) ctx #f)]
    [(history-key-action st kind mode key mods)
     => (λ (action)
          (values (recall-history st ctx mode action) ctx #f))]
    [else
     (define lkm (profile->keymap profile))
     (define layers (keymap-layers-for-focus kind mode))
     (define cmd (keymap-lookup lkm key mods layers))
     (define ev (tui:key-event key mods))
     (cond
       [(command? cmd)
        (define name (command-name cmd))
        (define handler (resolve-ui-command name ctx))
        (cond
          [handler (handler st ctx (cons key mods))]
          [(not (eq? kind 'input)) (values st ctx #f)]
          [else
           (define tr
             (parameterize ([current-input-mode mode])
               (editor-run-command (input-view-editor iv) cmd ev)))
           (handle-editor-transition st ctx tr)])]
       [(and (char? key)
             (not (tui:mods-ctrl? mods))
             (not (tui:mods-alt? mods)))
        (cond
          [(eq? kind 'input)
           (handle-editor-transition
            st ctx
            (outcome-transition
             (editor-insert-typed (input-view-editor iv) (string key) mode)
             'handled))]
          [(eq? kind 'completion)
           ;; Typing while completion is focused returns to the input window
           ;; and inserts normally so focus never traps text entry.
           (define st* (ui-state-set-focus st 'input))
           (handle-focused-key st* ctx key mods)]
          [else (values st ctx #f)])]
       [else
        (cond
          [(or (eq? kind 'input) (eq? kind 'completion))
           (values st ctx #f)]
          [else
           (values (scroll-bottom-window st focus-id key) ctx #f)])])]))

(define (ctrl-chord? key mods ch)
  (and (char? key)
       (char=? (char-downcase key) ch)
       (tui:mods-ctrl? mods)
       (not (tui:mods-alt? mods))
       (not (tui:mods-shift? mods))))

(define (second-key-no-mods? key mods ch)
  (and (char? key)
       (char=? (char-downcase key) ch)
       (not (tui:mods-ctrl? mods))
       (not (tui:mods-alt? mods))
       (not (tui:mods-shift? mods))))

;; Two-key prefixes:
;;   C-x d : query docs for the input cursor word/prefix
;;   C-w d : generic close-window (focused window, else topmost visible)
;; Any other second key cancels the prefix and is swallowed (no accidental text
;; insertion).
(define (handle-prefix-key st ctx key mods)
  (define prefix (ui-state-key-prefix st))
  (cond
    [(eq? prefix 'c-x)
     (define st0 (ui-state-set-key-prefix st #f))
     (cond
       [(second-key-no-mods? key mods #\d)
        (define handler (resolve-ui-command 'query-docs ctx))
        (if handler (handler st0 ctx #f) (values st0 ctx #f))]
       [else (values st0 ctx #f)])]
    [(eq? prefix 'c-w)
     (define st0 (ui-state-set-key-prefix st #f))
     (cond
       [(second-key-no-mods? key mods #\d)
        (define handler (resolve-ui-command 'close-window ctx))
        (if handler (handler st0 ctx #f) (values st0 ctx #f))]
       [else (values st0 ctx #f)])]
    [(ctrl-chord? key mods #\x)
     (values (ui-state-set-key-prefix st 'c-x) ctx #f)]
    [(ctrl-chord? key mods #\w)
     (values (ui-state-set-key-prefix st 'c-w) ctx #f)]
    [else
     (handle-focused-key (ui-state-set-key-prefix st #f) ctx key mods)]))

(define (ui-handle-key st ctx key mods)
  (handle-prefix-key st ctx key mods))

(define (ui-handle-paste st ctx text)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define mode (input-view-mode iv))
  (define tr (editor-dispatch-event ed (tui:paste-event #"" text) mode))
  (handle-editor-transition st ctx tr))

;; ── submit helpers ────────────────────────────────────────────────────

(define (derive-auto-mode st old-doc new-doc outcome ctx)
  (define iv (ui-state-input st))
  (define iv0
    (cond
      [(eq? outcome 'toggle-input-mode) iv]
      [(eq? old-doc new-doc) iv]
      [(input-view-locked? iv) iv]
      [else
       (define desired (input-mode-of-document new-doc))
       (if (eq? desired (input-view-mode iv))
           iv
           (input-view-set-mode iv desired #f))]))
  (define st0 (ui-state-set-input st iv0))
  ;; Prompt depends on mode/cwd/theme/profile, not on buffer text.  Avoid
  ;; rebuilding it on every keystroke when the mode did not change.
  (if (eq? iv0 iv)
      st0
      (ui-sync-input-prompt st0 ctx)))

(define (state-scroll-origin st)
  (input-layout-scroll-origin (layout-input (ui-state-input st))))

;; After the physical terminal scrolls up, keep the live input view at its new
;; physical row instead of letting a later shrink/re-layout snap it back down
;; to the stale pre-scroll anchor.  Snapping back would leave blank rows
;; between history and the prompt, and repeated completion open/close cycles
;; would keep scrolling those blank rows into scrollback.
(define (stabilize-input-anchor new-state)
  (define iv (ui-state-input new-state))
  (define top (input-layout-top-row (layout-input iv)))
  (if (= top (input-view-anchor-row iv))
      new-state
      (ui-state-set-input
       new-state
       (input-view-set-anchor iv top (input-view-anchor-col iv)))))

(define (maybe-scroll-up! caps old-state new-state)
  (define old-origin (state-scroll-origin old-state))
  (define new-origin (state-scroll-origin new-state))
  (cond
    [(< new-origin old-origin)
     ((ui-capabilities-scroll-up! caps) (- old-origin new-origin))
     (stabilize-input-anchor new-state)]
    [else new-state]))

(define (insert-indented-newline st ctx)
  ;; Close the completion dock first (input window re-expands), then insert the
  ;; continuation line and update completion policy.  Compare against the
  ;; original state so any net upward viewport movement still scrolls.
  (define st0 (ui-completion-close st))
  (define iv (ui-state-input st0))
  (define ed (input-view-editor iv))
  (define old-doc (editor-document ed))
  (define mode (input-view-mode iv))
  (define ed* (editor-insert-newline ed mode))
  (define iv0 (input-view-set-editor iv ed*))
  (define state1 (derive-auto-mode
                  (end-history-browse (ui-state-set-input st0 iv0) mode)
                  old-doc (editor-document ed*) 'handled ctx))
  (define state2
    (sync-docs-with-completion
     (completion-after-edit state1 ctx #t) ctx))
  (maybe-scroll-up! (ui-context-capabilities ctx) st state2))

(define (ui-completion-timer st ctx token)
  (define st1 (ui-completion-auto-fire st ctx token))
  (cond
    [(eq? st1 st) (values st ctx #f)]
    [else
     (define st2 (sync-docs-with-completion st1 ctx))
     (define st3 (maybe-scroll-up! (ui-context-capabilities ctx) st st2))
     (values st3 ctx #f)]))

;; ── submit ────────────────────────────────────────────────────────────

(define (ui-submit-plan st [profile default-display-profile])
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define src (editor-text ed))
  (define trimmed (string-trim src))
  (define mode (input-view-mode iv))
  (define im (resolve-input-mode profile mode))
  (define kind (input-mode-kind im))
  (define policy (input-mode-submit-policy im))
  (define ready?
    (case policy
      [(balanced) (repl-editor-ready? ed)]
      [(nonblank)
       (and (not (string=? trimmed ""))
            (not (shell-incomplete-source? src)))]
      [else
       (if (eq? kind 'repl)
           (repl-editor-ready? ed)
           (not (shell-incomplete-source? src)))]))
  (cond
    [(string=? src "") (list 'empty)]
    [(string=? trimmed "") (list 'newline)]
    [(not ready?) (list 'newline)]
    [(eq? kind 'repl) (list 'run-repl src)]
    [else (list 'run-shell src)]))

(define (reclaim-and-reset st ctx)
  (define caps (ui-context-capabilities ctx))
  (define (query-and-fix!)
    (define-values (ok? row col) ((ui-capabilities-query-cursor caps)))
    (cond
      [(and ok? (> col 0))
       ((ui-capabilities-commit-line! caps))
       ((ui-capabilities-query-cursor caps))]
      [else (values ok? row col)]))
  (define-values (ok? row col) (query-and-fix!))
  (define st* (reset-input-for-prompt (ui-state-set-running st #f) ctx))
  (if ok?
      (ui-state-set-input st* (input-view-set-anchor (ui-state-input st*) row col))
      st*))

;; Capabilities return their established positional values; run-source /
;; run-repl may append one extra value: a list of notice strings (captured
;; stderr / execution exceptions).  Fakes that only return the older values
;; remain valid.
(define (normalize-notice-value v)
  (cond
    [(list? v)
     (filter (λ (x) (and (string? x) (positive? (string-length x)))) v)]
    [(string? v)
     (filter (λ (s) (positive? (string-length s))) (string-split v "\n"))]
    [(not v) '()]
    [else (list (format "~a" v))]))

(define (capability-values thunk)
  (call-with-values thunk list))

;; Top-level REPL echo is for user-facing results.  Opaque/internal runtime
;; values (env/config-env snapshots, config-snapshots, lazy sh-comp values and
;; sh-def handles) are composable objects, not display values; pretty-printing
;; their transparent struct form leaks procedures and huge tables into the
;; terminal.  Users inspect environments explicitly with env-print / print-env
;; / print-save-env, computations with comp-display, and shell help/type/jobs
;; output is written directly by the command itself (unaffected here).
(define (top-level-printable? v)
  (and (not (void? v))
       (not (env? v))
       (not (config-env? v))
       (not (config-snapshot? v))
       (not (sh-comp? v))
       (not (sh-def-value? v))))

(define (printable-top-level-values vals)
  (filter top-level-printable? vals))

(define (notices-at vals index)
  (if (>= (length vals) (add1 index))
      (normalize-notice-value (list-ref vals index))
      '()))

(define (ui-submit st ctx)
  (define plan (ui-submit-plan st (ui-context-profile ctx)))
  (define caps (ui-context-capabilities ctx))
  (case (car plan)
    [(newline)
     (values (insert-indented-newline st ctx) ctx #f)]
    [(empty)
     ((ui-capabilities-commit-line! caps))
     (values (reclaim-and-reset (ui-completion-close st) ctx) ctx #f)]
    [(run-shell)
     ((ui-capabilities-commit-line! caps))
     (define state1
       (ui-state-set-history
        (ui-completion-close (ui-state-set-running st #t))
        (ui-history-add (ui-state-history st) 'shell (cadr plan))))
     (define cap-vals
       (capability-values
        (λ ()
          ((ui-capabilities-run-source caps)
           (ui-context-session ctx) (cadr plan)))))
     (define sess* (list-ref cap-vals 0))
     (define exit-code (list-ref cap-vals 2))
     (define notices (notices-at cap-vals 3))
     (define ctx* (ui-context-with-session ctx sess*))
     (define state1* (if (null? notices) state1 (ui-notice state1 notices ctx)))
     (cond
       [exit-code
        (values (ui-state-set-running state1* #f) ctx* exit-code)]
       [else
        (values (reclaim-and-reset state1* ctx*) ctx* #f)])]
    [(run-repl)
     ((ui-capabilities-commit-line! caps))
     (define state1
       (ui-state-set-history
        (ui-completion-close (ui-state-set-running st #t))
        (ui-history-add (ui-state-history st) 'repl (cadr plan))))
     (define cap-vals
       (capability-values
        (λ ()
          ((ui-capabilities-run-repl caps)
           (ui-context-session ctx) (cadr plan)))))
     (define sess* (list-ref cap-vals 0))
     (define vals (list-ref cap-vals 2))
     (define exit-code (list-ref cap-vals 3))
     (define notices (notices-at cap-vals 4))
     (define ctx* (ui-context-with-session ctx sess*))
     ((ui-capabilities-print-values! caps)
      (printable-top-level-values vals))
     (define state1* (if (null? notices) state1 (ui-notice state1 notices ctx)))
     (cond
       [exit-code
        (values (ui-state-set-running state1* #f) ctx* exit-code)]
       [else
        (values (reclaim-and-reset state1* ctx*) ctx* #f)])]
    [else
     (values st ctx #f)]))
