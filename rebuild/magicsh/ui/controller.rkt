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
         "../syntax/ast.rkt"
         "../syntax/parser.rkt"
         "../env/config.rkt"
         "../env/default.rkt"
         "../env/runtime.rkt"
         "../env/snapshot.rkt"
         "../session.rkt"
         "state.rkt"
         "context.rkt"
         "profile-view.rkt"
         "display-profile.rkt"
         "colon-command.rkt"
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

(define (env-cwd ctx)
  (with-handlers ([exn? (λ (e) (current-directory))])
    (runtime-env-cwd (session-runtime-env (ui-context-session ctx)))))

(define (sync-input-prompt st ctx)
  (define iv (ui-state-input st))
  (define prompt
    (profile-prompt-line (ui-context-profile ctx)
                         (input-view-mode iv)
                         (ui-state-theme st)
                         (env-cwd ctx)))
  (ui-state-set-input st (input-view-set-prompt-line iv prompt)))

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
  (sync-input-prompt (ui-state-set-input st iv**) ctx))

(define (sexp-editor-ready? ed)
  (define src (editor-text ed))
  (define scan (scan-sexp-text src))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (and (sexp-scan-complete? scan)
       (selection-empty? sel)
       (cursor-at-document-end? src (cons (point-line p) (point-column p)))))

(define (derive-auto-mode st old-text new-text outcome ctx)
  (define iv (ui-state-input st))
  (define iv0
    (cond
      [(or (eq? outcome 'toggle-input-mode) (string=? old-text new-text)) iv]
      [(input-view-locked? iv) iv]
      [else
       (define desired (input-mode-of-text new-text))
       (if (eq? desired (input-view-mode iv))
           iv
           (input-view-set-mode iv desired #f))]))
  (sync-input-prompt (ui-state-set-input st iv0) ctx))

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
  (define mode (input-view-mode iv))
  (define ed* (editor-insert-newline ed mode))
  (define iv0 (input-view-set-editor iv ed*))
  (maybe-scroll-up!
   (ui-context-capabilities ctx)
   st
   (derive-auto-mode (ui-state-set-input st iv0)
                     (editor-text ed) (editor-text ed*) 'handled ctx)))

;; ── pure mode / state helpers ─────────────────────────────────────────

(define (state-with-mode st ctx mode locked?)
  (sync-input-prompt (ui-state-set-mode st mode locked?) ctx))

(define (state-with-theme st ctx theme)
  (define iv (ui-state-input st))
  (define iv1 (input-view-set-face-override iv (theme-face-override theme)))
  (sync-input-prompt
   (ui-state-set-theme (ui-state-set-input st iv1) theme)
   ctx))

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
  (values (sync-input-prompt (ui-state-toggle-mode st) ctx) ctx #f))

(define (ui-set-theme st ctx theme)
  (values (state-with-theme st ctx theme) ctx #f))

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
       (define diff (config-env-diff default-config-env
                                     (session-config-env (ui-context-session ctx))))
       (values (ui-state-open-config-diff st diff) ctx #f))]
    [else #f]))

(define (handle-editor-transition st ctx tr old-text)
  (define ed* (transition-state tr))
  (define outcome (transition-outcome tr))
  (define state0
    (ui-state-set-input st (input-view-set-editor (ui-state-input st) ed*)))
  (define state1
    (maybe-scroll-up!
     (ui-context-capabilities ctx)
     st
     (derive-auto-mode state0 old-text (editor-text ed*) outcome ctx)))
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
  (define old-text (editor-text ed))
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
           (handle-editor-transition
            st ctx
            (editor-run-command ed cmd tui-ev)
            old-text)])])]
    [(and (char? key)
          (not (tui:mods-ctrl? mods))
          (not (tui:mods-alt? mods)))
     (handle-editor-transition
      st ctx
      (outcome-transition (editor-insert ed (string key)) 'handled)
      old-text)]
    [else (values st ctx #f)]))

(define (ui-handle-paste st ctx text)
  (define iv (ui-state-input st))
  (define ed (input-view-editor iv))
  (define mode (input-view-mode iv))
  (define old-text (editor-text ed))
  (define tr (editor-dispatch-event ed (tui:paste-event #"" text) mode))
  (handle-editor-transition st ctx tr old-text))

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

;; ── colon display commands ────────────────────────────────────────────

(define (apply-colon-builtin base ctx name args)
  (define profile (ui-context-profile ctx))
  (define caps (ui-context-capabilities ctx))
  (define (notice msg)
    (values (ui-notice base (list msg)) ctx #f))
  (case name
    [("env" "diff")
     (define diff (config-env-diff default-config-env
                                   (session-config-env (ui-context-session ctx))))
     (values (ui-state-open-config-diff base diff) ctx #f)]
    [("help")
     (values (ui-state-open-help base) ctx #f)]
    [("close")
     (values (ui-state-close-panels base) ctx #f)]
    [("clear")
     (values (ui-state-clear-notices base) ctx #f)]
    [("mode")
     (define which (and (pair? args) (car args)))
     (cond
       [(equal? which "shell")
        (values (state-with-mode base ctx 'shell #f) ctx #f)]
       [(equal? which "sexp")
        (values (state-with-mode base ctx 'sexp #t) ctx #f)]
       [else (notice "usage: :mode shell|sexp")])]
    [("theme")
     (define which (and (pair? args) (car args)))
     (define preset (and which (theme-preset (string->symbol which))))
     (cond
       [preset (values (state-with-theme base ctx preset) ctx #f)]
       [else
        (notice (format "unknown theme: ~a (available: ~a)"
                        (or which "")
                        (string-join (map symbol->string theme-preset-names) " ")))])]
    [("snapshot-save")
     (define path (string-join args " "))
     (cond
       [(string=? path "") (notice "usage: :snapshot-save FILE")]
       [else
        (define-values (sess* msg)
          ((ui-capabilities-save-snapshot! caps)
           (ui-context-session ctx) path))
        (values (ui-notice base (list msg))
                (ui-context-with-session ctx sess*)
                #f)])]
    [("snapshot-load")
     (define path (string-join args " "))
     (cond
       [(string=? path "") (notice "usage: :snapshot-load FILE")]
       [else
        (define-values (sess* msg)
          ((ui-capabilities-load-snapshot! caps)
           (ui-context-session ctx) path))
        (values (ui-notice base (list msg))
                (ui-context-with-session ctx sess*)
                #f)])]
    [else
     (notice (format "unknown display command: :~a" name))]))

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
