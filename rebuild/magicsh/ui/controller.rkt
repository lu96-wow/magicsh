#lang racket

;;; rebuild/magicsh/ui/controller.rkt
;;;
;;; Domain API for the default REPL UI.  State is immutable; capability
;;; functions (run command/sexp, cursor query, terminal commit/scroll, snapshot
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
         "../env/config.rkt"
         "../session.rkt"
         "../editor/model.rkt"
         "../editor/state.rkt"
         "../editor/keymap.rkt"
         "../editor/command.rkt"
         "../editor/commands.rkt"
         "../editor/dispatch.rkt"
         "../editor/edit.rkt"
         "../editor/sexp-scan.rkt"
         "../syntax/parser.rkt"
         "state.rkt"
         "context.rkt"
         "profile-view.rkt"
         "display-profile.rkt"
         "prompt-sync.rkt"
         "theme.rkt"
         "input-view.rkt"
         "geometry.rkt"
         "window.rkt"
         "focus.rkt"
         "completion.rkt")

(provide
 make-default-ui-state
 ui-submit-plan
 ui-handle-key
 ui-handle-paste
 ui-submit
 ui-cancel
 ui-toggle-mode
 ui-notice
 ui-resize
 ui-clear-notices
 ui-set-theme
 ui-focus-window
 ui-focus-move
 ui-focus-cycle)

;; ── initial state / prompt sync ───────────────────────────────────────

(define (make-default-ui-state profile
                               #:rows [rows 24]
                               #:cols [cols 80]
                               #:reserve [reserve 0]
                               #:anchor-row [anchor-row 0]
                               #:anchor-col [anchor-col 0]
                               #:cwd [cwd (current-directory)]
                               #:theme [theme #f])
  (define active-theme (or theme (resolve-theme profile)))
  (define editor
    (editor-set-keymap (default-editor) (profile->keymap profile)))
  (define prompt (profile-prompt-line profile 'shell active-theme cwd))
  (define iv (make-input-view
              #:editor editor
              #:prompt-line prompt
              #:mode 'shell
              #:locked? #f
              #:rows rows #:cols cols #:reserve reserve
              #:anchor-row anchor-row #:anchor-col anchor-col
              #:face-override (theme-face-override active-theme)))
  (make-ui-state iv '() #f active-theme))

(define (reset-input-for-prompt st ctx)
  (define iv (ui-state-input st))
  (define iv* (input-view-reset iv))
  (define iv** (if (input-view-locked? iv*)
                   iv*
                   (input-view-set-mode iv* 'shell #f)))
  (define st1 (ui-state-set-completion st (completion-closed-state)))
  (ui-sync-input-prompt (ui-state-set-input st1 iv**) ctx))

(define (sexp-editor-ready? ed)
  (define src (editor-text ed))
  (define scan (scan-sexp-text src))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (and (sexp-scan-complete? scan)
       (selection-empty? sel)
       (cursor-at-document-end? src (cons (point-line p) (point-column p)))))

;; ── completion candidate refresh (pure helpers + context pool) ────────

(define sexp-completion-keywords
  '("begin" "bind-shell-command" "cond" "define" "define-sh" "filter"
    "format" "if" "lambda" "let" "let*" "map" "require" "sh-cmd"
    "sh-pipe" "sh-run" "sh-seq" "string-append"))

(define (completion-pool-for ctx mode)
  (define cfg (session-config-env (ui-context-session ctx)))
  (case mode
    [(shell)
     (append (config-env-binding-keys cfg)
             (config-env-var-keys cfg))]
    [(sexp)
     (append (map symbol->string (config-env-def-keys cfg))
             sexp-completion-keywords)]
    [else '()]))

(define (input-line-text iv line)
  (define lines (string-split (input-view-text iv) "\n" #:trim? #f))
  (if (and (>= line 0) (< line (length lines)))
      (list-ref lines line)
      ""))

(define (refresh-completion st ctx)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define p (input-view-cursor-point iv))
  (define line (point-line p))
  (define col (point-column p))
  (define line-text (input-line-text iv line))
  (define-values (prefix prefix-start)
    (completion-prefix-at line-text col mode))
  (define candidates
    (completion-filter (completion-pool-for ctx mode) prefix))
  (define cs
    (completion-update-state (ui-state-completion st)
                             candidates prefix prefix-start line col))
  (ui-state-set-completion st cs))

(define (completion-content-height st)
  (define w (window-state-ref (ui-state-windows st) 'completion))
  (if w
      (max 1 (rect-h (window-content-rect w)))
      1))

(define (completion-open? st)
  (completion-state-open? (ui-state-completion st)))

(define (close-completion st)
  (ui-state-set-completion st (completion-closed-state)))

(define (move-completion st step)
  (define cs (ui-state-completion st))
  (if (not (completion-state-open? cs))
      st
      (ui-state-set-completion
       st
       (completion-move-state cs step (completion-content-height st)))))

(define (string-prefix? s prefix)
  (and (>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (accept-completion st)
  (define cs (ui-state-completion st))
  (cond
    [(not (completion-state-open? cs)) st]
    [else
     (define cands (completion-state-candidates cs))
     (define idx (max 0 (min (completion-state-index cs)
                             (sub1 (length cands)))))
     (define cand (list-ref cands idx))
     (define prefix (completion-state-prefix cs))
     (define suffix
       (if (string-prefix? cand prefix)
           (substring cand (string-length prefix))
           ""))
     (define st1 (close-completion st))
     (define iv (ui-state-input st1))
     (define ed* (if (string=? suffix "")
                     (input-view-editor iv)
                     (editor-insert (input-view-editor iv) suffix)))
     (define iv* (input-view-set-editor iv ed*))
     (define st2 (ui-state-set-input st1 iv*))
     ;; Accepting a candidate always returns editing focus to the input window.
     (ui-state-set-focus st2 'input)]))

(define (open-and-focus-completion st ctx)
  (define st1 (refresh-completion st ctx))
  (cond
    [(completion-open? st1) (ui-state-set-focus st1 'completion)]
    [else st1]))

;; ── pure mode / state helpers ─────────────────────────────────────────

(define (ui-notice st lines)
  (ui-state-set-notices st
                        (append (ui-state-notices st) lines)))

(define (ui-resize st rows cols)
  (ui-state-resize st rows cols))

(define (ui-clear-notices st)
  (ui-state-clear-notices st))

(define (ui-cancel st ctx)
  (values (reset-input-for-prompt st ctx) ctx #f))

(define (ui-toggle-mode st ctx)
  (define st1 (close-completion (ui-state-toggle-mode st)))
  (values (ui-sync-input-prompt st1 ctx) ctx #f))

(define (ui-set-theme st ctx theme)
  (values (ui-state-with-theme st ctx theme) ctx #f))

;; ── focus actions ─────────────────────────────────────────────────────

(define (ui-focus-window st ctx id)
  (values (ui-state-set-focus st id) ctx #f))

(define (ui-focus-move st ctx dir)
  (define to (focus-neighbor (ui-state-windows st)
                             (ui-state-focus-id st) dir))
  (values (if to (ui-state-set-focus st to) st) ctx #f))

(define (ui-focus-cycle st ctx [step 1])
  (define to (focus-cycle (ui-state-windows st) step))
  (values (if to (ui-state-set-focus st to) st) ctx #f))

;; ── key / paste dispatch ──────────────────────────────────────────────

(define (builtin-ui-command name)
  (case name
    [(clear-notices)
     (λ (st ctx _arg) (values (ui-state-clear-notices st) ctx #f))]
    [(completion-up)
     (λ (st ctx _arg) (values (move-completion st -1) ctx #f))]
    [(completion-down)
     (λ (st ctx _arg) (values (move-completion st 1) ctx #f))]
    [(completion-next)
     (λ (st ctx _arg) (values (move-completion st 1) ctx #f))]
    [(completion-accept)
     (λ (st ctx _arg) (values (accept-completion st) ctx #f))]
    [(completion-close)
     (λ (st ctx _arg) (values (close-completion st) ctx #f))]
    [(focus-next-window)
     (λ (st ctx arg)
       (define step (if (and (pair? arg) (integer? (cdr arg))) (cdr arg) 1))
       (ui-focus-cycle st ctx step))]
    [(focus-completion)
     (λ (st ctx _arg)
       (define st* (open-and-focus-completion st ctx))
       (define st** (maybe-scroll-up! (ui-context-capabilities ctx) st st*))
       (values st** ctx #f))]
    [(focus-up)
     (λ (st ctx _arg) (ui-focus-move st ctx 'up))]
    [(focus-down)
     (λ (st ctx _arg) (ui-focus-move st ctx 'down))]
    [(focus-left)
     (λ (st ctx _arg) (ui-focus-move st ctx 'left))]
    [(focus-right)
     (λ (st ctx _arg) (ui-focus-move st ctx 'right))]
    [else #f]))

(define (resolve-ui-command name ctx)
  (define profile (ui-context-profile ctx))
  (define override (display-profile-command-ref profile name #f))
  (if (procedure? override)
      override
      (builtin-ui-command name)))

;; Completion owns navigation/accept/close keys while its document is open,
;; even when editing focus stays in the input window.
(define (completion-key-command key mods)
  (define ctrl? (tui:mods-ctrl? mods))
  (define alt? (tui:mods-alt? mods))
  (cond
    [(and (not ctrl?) (not alt?))
     (case key
       [(up) 'completion-up]
       [(down) 'completion-down]
       [(tab) 'completion-next]
       [(enter) 'completion-accept]
       [(escape) 'completion-close]
       [else #f])]
    [(and ctrl? (not alt?) (char? key)
          (char=? (char-downcase key) #\g))
     'completion-close]
    [else #f]))

(define (handle-editor-transition st ctx tr)
  (define old-ed (input-view-editor (ui-state-input st)))
  (define old-doc (editor-document old-ed))
  (define ed* (transition-state tr))
  (define outcome (transition-outcome tr))
  (define state0
    (ui-state-set-input st (input-view-set-editor (ui-state-input st) ed*)))
  (define state1
    (derive-auto-mode state0 old-doc (editor-document ed*) outcome ctx))
  (cond
    [(eq? outcome 'submit) (ui-submit state1 ctx)]
    [(eq? outcome 'cancel) (ui-cancel state1 ctx)]
    [(eq? outcome 'toggle-input-mode) (ui-toggle-mode state1 ctx)]
    [else
     ;; Refresh completion before comparing scroll-origin: opening/growing the
     ;; bottom dock shrinks the input window and can push the input upward.
     (define state2 (refresh-completion state1 ctx))
     (define state3
       (maybe-scroll-up! (ui-context-capabilities ctx) st state2))
     (values state3 ctx #f)]))

(define (keymap-layers-for-focus kind mode)
  (case kind
    [(completion) '(completion global)]
    [(input) (list mode 'editor 'global)]
    [else '(global)]))

(define (handle-focused-key st ctx key mods)
  (define profile (ui-context-profile ctx))
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define fw (ui-state-focus-window st))
  (define kind (and fw (window-kind fw)))
  ;; Keep completion navigation bound while its document is open in the input
  ;; window too (edit-tui completion key-owner behavior).
  (define comp-cmd
    (and (completion-key-command key mods)
         (or (eq? kind 'input) (eq? kind 'completion))
         (completion-key-command key mods)))
  (cond
    [(and comp-cmd (completion-open? st))
     (define handler (resolve-ui-command comp-cmd ctx))
     (if handler
         (handler st ctx (cons key mods))
         (values st ctx #f))]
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
          ;; Typing while completion is focused returns to the input window
          ;; and inserts normally so focus never traps text entry.
          [else
           (define st* (ui-state-set-focus st 'input))
           (handle-focused-key st* ctx key mods)])]
       [else (values st ctx #f)])]))

(define (ui-handle-key st ctx key mods)
  (handle-focused-key st ctx key mods))

(define (ui-handle-paste st ctx text)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define mode (input-view-mode iv))
  (define tr (editor-dispatch-event ed (tui:paste-event #"" text) mode))
  (handle-editor-transition st ctx tr))

;; ── submit helpers ────────────────────────────────────────────────────

(define (sexp-mode? st) (eq? (input-view-mode (ui-state-input st)) 'sexp))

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
  ;; continuation line and refresh completion.  Compare against the original
  ;; state so any net upward viewport movement still scrolls the terminal.
  (define st0 (close-completion st))
  (define iv (ui-state-input st0))
  (define ed (input-view-editor iv))
  (define old-doc (editor-document ed))
  (define mode (input-view-mode iv))
  (define ed* (editor-insert-newline ed mode))
  (define iv0 (input-view-set-editor iv ed*))
  (define state1
    (refresh-completion
     (derive-auto-mode (ui-state-set-input st0 iv0)
                       old-doc (editor-document ed*) 'handled ctx)
     ctx))
  (maybe-scroll-up! (ui-context-capabilities ctx) st state1))

;; ── submit ────────────────────────────────────────────────────────────

(define (ui-submit-plan st)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define src (editor-text ed))
  (define trimmed (string-trim src))
  (define mode (input-view-mode iv))
  (cond
    [(string=? src "") (list 'empty)]
    [(string=? trimmed "") (list 'newline)]
    [(eq? mode 'sexp)
     (if (sexp-editor-ready? ed)
         (list 'run-sexp src)
         (list 'newline))]
    [else
     (if (shell-incomplete-source? src)
         (list 'newline)
         (list 'run-shell src))]))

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

(define (ui-submit st ctx)
  (define plan (ui-submit-plan st))
  (define caps (ui-context-capabilities ctx))
  (case (car plan)
    [(newline)
     (values (insert-indented-newline st ctx) ctx #f)]
    [(empty)
     ((ui-capabilities-commit-line! caps))
     (values (reclaim-and-reset (close-completion st) ctx) ctx #f)]
    [(run-shell)
     ((ui-capabilities-commit-line! caps))
     (define state1 (close-completion (ui-state-set-running st #t)))
     (define-values (sess* status exit-code)
       ((ui-capabilities-run-source caps)
        (ui-context-session ctx) (cadr plan)))
     (define ctx* (ui-context-with-session ctx sess*))
     (cond
       [exit-code
        (values (ui-state-set-running state1 #f) ctx* exit-code)]
       [else
        (values (reclaim-and-reset state1 ctx*) ctx* #f)])]
    [(run-sexp)
     ((ui-capabilities-commit-line! caps))
     (define state1 (close-completion (ui-state-set-running st #t)))
     (define-values (sess* status vals exit-code)
       ((ui-capabilities-run-sexp caps)
        (ui-context-session ctx) (cadr plan)))
     (define ctx* (ui-context-with-session ctx sess*))
     ((ui-capabilities-print-values! caps) vals)
     (cond
       [exit-code
        (values (ui-state-set-running state1 #f) ctx* exit-code)]
       [else
        (values (reclaim-and-reset state1 ctx*) ctx* #f)])]
    [else
     (values st ctx #f)]))
