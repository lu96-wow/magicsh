#lang racket

;;; Tests for session-only input history: pure history lanes and UI integration
;;; (submit records entries, Up/Down recall at document boundaries, drafts,
;;; per-mode isolation, cancellation and manual edits end browsing).

(require rackunit
         (prefix-in tui: tui)
         "../magicsh/ui/core/history.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/editor/model.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define alt-mods (tui:mods #f #t #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (press st ctx key [mods no-mods])
  (define-values (s* _c _e) (ui-handle-key st ctx key mods))
  s*)

(define (submit-text st ctx text)
  (define-values (s* ctx* _exit) (ui-submit (type-text st ctx text) ctx))
  (values s* ctx*))

(define (input-text st)
  (input-view-text (ui-state-input st)))

;; ── pure history algebra ──────────────────────────────────────────────

(test-case "history lanes append, dedupe, ignore blanks, and browse with draft"
  (define h0 (ui-history-empty))
  (check-equal? (ui-history-entries h0 'shell) '())

  (define h1 (ui-history-add h0 'shell "echo one"))
  (define h2 (ui-history-add h1 'shell "echo two"))
  (define h3 (ui-history-add h2 'shell "echo two"))
  (define h4 (ui-history-add h3 'shell "   "))
  (check-equal? (ui-history-entries h4 'shell) '("echo one" "echo two"))
  (check-false (ui-history-browsing? h4 'shell))

  ;; Up saves current draft, walks older entries, clamps at oldest.
  (define-values (h5 t1) (ui-history-prev h4 'shell "draft"))
  (check-equal? t1 "echo two")
  (check-true (ui-history-browsing? h5 'shell))
  (define-values (h6 t2) (ui-history-prev h5 'shell ""))
  (check-equal? t2 "echo one")
  (define-values (h7 t3) (ui-history-prev h6 'shell ""))
  (check-equal? t3 "echo one")
  (check-equal? h7 h6)

  ;; Down walks newer entries then restores the saved draft.
  (define-values (h8 t4) (ui-history-next h7 'shell ""))
  (check-equal? t4 "echo two")
  (define-values (h9 t5) (ui-history-next h8 'shell ""))
  (check-equal? t5 "draft")
  (check-false (ui-history-browsing? h9 'shell))

  ;; Adding an entry clears browsing/draft.
  (define-values (hb _tb) (ui-history-prev h4 'shell "draft"))
  (define hc (ui-history-add hb 'shell "echo three"))
  (check-false (ui-history-browsing? hc 'shell))
  (check-equal? (ui-history-entries hc 'shell)
                '("echo one" "echo two" "echo three"))

  ;; Lanes are independent per input mode.
  (check-equal? (ui-history-entries hc 'repl) '())
  (define hs (ui-history-add hc 'repl "(+ 1 2)"))
  (check-equal? (ui-history-entries hs 'shell)
                '("echo one" "echo two" "echo three"))
  (check-equal? (ui-history-entries hs 'repl) '("(+ 1 2)")))

(test-case "history reset-browse keeps entries but ends navigation"
  (define h (ui-history-add (ui-history-add (ui-history-empty) 'shell "a")
                            'shell "b"))
  (define-values (hb _t) (ui-history-prev h 'shell "draft"))
  (check-true (ui-history-browsing? hb 'shell))
  (define hr (ui-history-reset-browse hb 'shell))
  (check-false (ui-history-browsing? hr 'shell))
  (check-equal? (ui-history-entries hr 'shell) '("a" "b")))

;; ── UI integration ────────────────────────────────────────────────────

(test-case "submitted shell commands become session history and recall with Up/Down"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "echo one"))
  (define-values (st2 ctx2) (submit-text st1 ctx1 "echo two"))
  (check-equal? (input-text st2) "")
  (check-equal? (ui-history-entries (ui-state-history st2) 'shell)
                '("echo one" "echo two"))

  ;; Up recalls newest, then older; stays on oldest.
  (define st3 (press st2 ctx2 'up))
  (check-equal? (input-text st3) "echo two")
  (define st4 (press st3 ctx2 'up))
  (check-equal? (input-text st4) "echo one")
  (define st5 (press st4 ctx2 'up))
  (check-equal? (input-text st5) "echo one")

  ;; Down returns to newest then to the empty draft.
  (define st6 (press st5 ctx2 'down))
  (check-equal? (input-text st6) "echo two")
  (define st7 (press st6 ctx2 'down))
  (check-equal? (input-text st7) "")
  (check-false (ui-history-browsing? (ui-state-history st7) 'shell)))

(test-case "Up preserves the typed draft and Down restores it"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "echo one"))
  (define st2 (type-text st1 ctx1 "half typed"))
  (define st3 (press st2 ctx1 'up))
  (check-equal? (input-text st3) "echo one")
  (define st4 (press st3 ctx1 'down))
  (check-equal? (input-text st4) "half typed")
  (check-false (ui-history-browsing? (ui-state-history st4) 'shell)))

(test-case "editing a recalled entry ends browsing"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "echo one"))
  (define st2 (press st1 ctx1 'up))
  (check-equal? (input-text st2) "echo one")
  (define st3 (type-text st2 ctx1 "x"))
  (check-equal? (input-text st3) "echo onex")
  (check-false (ui-history-browsing? (ui-state-history st3) 'shell))
  ;; Cursor is at end of the single line, so Down is a no-op motion (not recall).
  (define st4 (press st3 ctx1 'down))
  (check-equal? (input-text st4) "echo onex"))

(test-case "history is isolated per input mode"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "echo sh"))
  (define-values (st2 ctx2 _e1) (ui-toggle-mode st1 ctx1))
  (check-equal? (input-view-mode (ui-state-input st2)) 'repl)
  (define-values (st3 ctx3) (submit-text st2 ctx2 "(+ 1 2)"))
  (check-equal? (input-view-mode (ui-state-input st3)) 'repl)
  (define st4 (press st3 ctx3 'up))
  (check-equal? (input-text st4) "(+ 1 2)")
  (define st5 (press st4 ctx3 'up))
  (check-equal? (input-text st5) "(+ 1 2)")
  ;; Back to shell mode: only shell entries are visible.
  (define-values (st6 ctx6 _e2) (ui-toggle-mode st5 ctx3))
  (check-equal? (input-view-mode (ui-state-input st6)) 'shell)
  (define st7 (press st6 ctx6 'up))
  (check-equal? (input-text st7) "echo sh"))

(test-case "cancel ends browsing but keeps entries"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "echo one"))
  (define st2 (press st1 ctx1 'up))
  (check-true (ui-history-browsing? (ui-state-history st2) 'shell))
  (define-values (st3 ctx3 _exit) (ui-cancel st2 ctx1))
  (check-equal? (input-text st3) "")
  (check-false (ui-history-browsing? (ui-state-history st3) 'shell))
  (check-equal? (ui-history-entries (ui-state-history st3) 'shell)
                '("echo one"))
  (define st4 (press st3 ctx3 'up))
  (check-equal? (input-text st4) "echo one"))

(test-case "Up/Down move lines inside multi-line input before recalling history"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define-values (st1 ctx1) (submit-text st0 ctx "old command"))
  (define st2 (type-text st1 ctx1 "line1"))
  (define st3 (press st2 ctx1 'enter alt-mods))
  (define st4 (type-text st3 ctx1 "line2"))
  (check-equal? (input-text st4) "line1\nline2")
  (check-equal? (point-line (input-view-cursor-point (ui-state-input st4))) 1)
  ;; Up from line 2 moves to line 1 instead of recalling history.
  (define st5 (press st4 ctx1 'up))
  (check-equal? (input-text st5) "line1\nline2")
  (check-equal? (point-line (input-view-cursor-point (ui-state-input st5))) 0)
  (check-false (ui-history-browsing? (ui-state-history st5) 'shell))
  ;; Up on the first line now recalls the previous command.
  (define st6 (press st5 ctx1 'up))
  (check-equal? (input-text st6) "old command"))
