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

(require racket/list
         racket/string
         (prefix-in tui: tui)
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
         "colon-command.rkt"
         "colon-builtins.rkt"
         "prompt-sync.rkt"
         "theme.rkt"
         "input-view.rkt")

(provide
 make-default-ui-state
 ui-submit-plan
 ui-handle-key
 ui-handle-paste
 ui-handle-colon
 ui-submit
 ui-cancel
 ui-toggle-mode
 ui-notice
 ui-resize
 ui-clear-notices
 ui-open-help
 ui-open-config-diff
 ui-close-panels
 ui-set-theme)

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
  (make-ui-state iv '() #f #f #f active-theme))

(define (reset-input-for-prompt st ctx)
  (define iv (ui-state-input st))
  (define iv* (input-view-reset iv))
  (define iv** (if (input-view-locked? iv*)
                   iv*
                   (input-view-set-mode iv* 'shell #f)))
  (ui-sync-input-prompt (ui-state-set-input st iv**) ctx))

(define (sexp-editor-ready? ed)
  (define src (editor-text ed))
  (define scan (scan-sexp-text src))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (and (sexp-scan-complete? scan)
       (selection-empty? sel)
       (cursor-at-document-end? src (cons (point-line p) (point-column p)))))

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

(define (maybe-scroll-up! caps old-state new-state)
  (define old-origin (state-scroll-origin old-state))
  (define new-origin (state-scroll-origin new-state))
  (when (< new-origin old-origin)
    ((ui-capabilities-scroll-up! caps) (- old-origin new-origin)))
  new-state)

(define (insert-indented-newline st ctx)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define old-doc (editor-document ed))
  (define mode (input-view-mode iv))
  (define ed* (editor-insert-newline ed mode))
  (define iv0 (input-view-set-editor iv ed*))
  (maybe-scroll-up!
   (ui-context-capabilities ctx)
   st
   (derive-auto-mode (ui-state-set-input st iv0)
                     old-doc (editor-document ed*) 'handled ctx)))

;; ── pure mode / state helpers ─────────────────────────────────────────

(define (ui-notice st lines)
  (ui-state-set-notices st
                        (append (ui-state-notices st) lines)))

(define (ui-resize st rows cols)
  (ui-state-resize st rows cols))

(define (ui-clear-notices st)
  (ui-state-clear-notices st))

(define (ui-open-help st)
  (ui-state-open-help st))

(define (ui-open-config-diff st diff)
  (ui-state-open-config-diff st diff))

(define (ui-close-panels st)
  (ui-state-close-panels st))

(define (ui-cancel st ctx)
  (values (reset-input-for-prompt st ctx) ctx #f))

(define (ui-toggle-mode st ctx)
  (values (ui-sync-input-prompt (ui-state-toggle-mode st) ctx) ctx #f))

(define (ui-set-theme st ctx theme)
  (values (ui-state-with-theme st ctx theme) ctx #f))

;; ── key / paste dispatch ──────────────────────────────────────────────

(define (builtin-ui-command name)
  (case name
    [(clear-notices)
     (λ (st ctx _arg) (values (ui-state-clear-notices st) ctx #f))]
    [(open-help)
     (λ (st ctx _arg) (values (ui-state-open-help st) ctx #f))]
    [(close-panel)
     (λ (st ctx _arg) (values (ui-state-close-panels st) ctx #f))]
    [(open-config-diff)
     (λ (st ctx _arg)
       (values (ui-state-open-config-diff st (ui-current-config-diff ctx)) ctx #f))]
    [else #f]))

(define (handle-editor-transition st ctx tr)
  (define old-ed (input-view-editor (ui-state-input st)))
  (define old-doc (editor-document old-ed))
  (define ed* (transition-state tr))
  (define outcome (transition-outcome tr))
  (define state0
    (ui-state-set-input st (input-view-set-editor (ui-state-input st) ed*)))
  (define state1
    (maybe-scroll-up!
     (ui-context-capabilities ctx)
     st
     (derive-auto-mode state0 old-doc (editor-document ed*) outcome ctx)))
  (cond
    [(eq? outcome 'submit) (ui-submit state1 ctx)]
    [(eq? outcome 'cancel) (ui-cancel state1 ctx)]
    [(eq? outcome 'toggle-input-mode) (ui-toggle-mode state1 ctx)]
    [else (values state1 ctx #f)]))

(define (ui-handle-key st ctx key mods)
  (define profile (ui-context-profile ctx))
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define mode (input-view-mode iv))
  (define lkm (profile->keymap profile))
  (define cmd (keymap-lookup lkm key mods (list mode 'editor 'global)))
  (define tui-ev (tui:key-event key mods))
  (cond
    [(command? cmd)
     (define name (command-name cmd))
     (define override (display-profile-command-ref profile name #f))
     (cond
       [(procedure? override)
        (override st ctx (cons key mods))]
       [else
        (define builtin (builtin-ui-command name))
        (cond
          [builtin (builtin st ctx (cons key mods))]
          [else
           (define tr
             (parameterize ([current-input-mode mode])
               (editor-run-command ed cmd tui-ev)))
           (handle-editor-transition st ctx tr)])])]
    [(and (char? key)
          (not (tui:mods-ctrl? mods))
          (not (tui:mods-alt? mods)))
     (handle-editor-transition
      st ctx
      (outcome-transition (editor-insert-typed ed (string key) mode) 'handled))]
    [else (values st ctx #f)]))

(define (ui-handle-paste st ctx text)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define mode (input-view-mode iv))
  (define tr (editor-dispatch-event ed (tui:paste-event #"" text) mode))
  (handle-editor-transition st ctx tr))

;; ── submit ────────────────────────────────────────────────────────────

(define (ui-submit-plan st)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define src (editor-text ed))
  (define trimmed (string-trim src))
  (define mode (input-view-mode iv))
  (cond
    [(colon-command? trimmed) (list 'colon trimmed)]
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
    [(colon)
     (ui-handle-colon st ctx (cadr plan))]
    [(newline)
     (values (insert-indented-newline st ctx) ctx #f)]
    [(empty)
     ((ui-capabilities-commit-line! caps))
     (values (reclaim-and-reset st ctx) ctx #f)]
    [(run-shell)
     ((ui-capabilities-commit-line! caps))
     (define state1 (ui-state-set-running st #t))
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
     (define state1 (ui-state-set-running st #t))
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

(define (ui-handle-colon st ctx input)
  (define trimmed (string-trim input))
  (define-values (name args) (parse-colon-command trimmed))
  (define base (reset-input-for-prompt st ctx))
  (define profile (ui-context-profile ctx))
  (define custom (display-profile-command-ref profile name #f))
  (cond
    [(procedure? custom)
     (custom base ctx args)]
    [else
     (apply-colon-builtin base ctx name args)]))
