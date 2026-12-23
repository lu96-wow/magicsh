#lang racket

;;; Tests for the notices/error bottom window and the generic C-w d close key:
;;;   * hidden by default, visible only when notices/errors exist
;;;   * projects notice lines with notice/error faces, newest lines preferred
;;;   * closing dismisses/clears notices and restores input focus
;;;   * C-w d closes the focused/topmost visible window for every kind

(require rackunit
         racket/string
         (prefix-in tui: tui)
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/window.rkt"
         "../magicsh/ui/core/stack.rkt"
         "../magicsh/ui/apps/notices.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/apps/docs.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (press st ctx key mods)
  (define-values (s c e) (ui-handle-key st ctx key mods))
  (values s c e))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (query-docs st ctx)
  (define-values (s1 c1 _e1) (press st ctx #\x ctrl-mods))
  (define-values (s2 c2 e2) (press s1 c1 #\d no-mods))
  (values s2 c2 e2))

(define (close-window-key st ctx)
  (define-values (s1 c1 _e1) (press st ctx #\w ctrl-mods))
  (define-values (s2 c2 e2) (press s1 c1 #\d no-mods))
  (values s2 c2 e2))

;; ── notices window projection ─────────────────────────────────────────

(test-case "notices window is hidden until a notice/error appears"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define nw0 (bottom-stack-ref (ui-state-stack st0) 'notices))
  (check-true (window? nw0))
  (check-false (window-visible? nw0))
  (check-false (ui-notices-open? st0))
  (check-equal? (bottom-layout-window-rect (ui-state-layout st0) 'notices) #f)
  (check-equal? (ui-state-notices st0) '())

  ;; Adding a notice opens the window without stealing focus from input.
  (define st1 (ui-notice st0 '("Done sleep 1")))
  (check-true (ui-notices-open? st1))
  (check-equal? (ui-state-focus-id st1) 'input)
  (define nw1 (bottom-stack-ref (ui-state-stack st1) 'notices))
  (check-true (window-visible? nw1))
  (check-false (window-show-cursor? nw1))
  (check-equal? (window-text nw1) "Done sleep 1")
  (check-equal? (hash-ref (window-meta nw1) 'line-faces) '(notice))
  (check-not-false (bottom-layout-window-rect (ui-state-layout st1) 'notices))
  (check-true (string-contains? (screen-text (ui-render st1 ctx))
                                "Done sleep 1"))
  ;; Cursor stays in the input area.
  (check-equal? (input-view-text (ui-state-input st1)) "")
  (check-true (cursor? (screen-primary-cursor (ui-render st1 ctx))))

  ;; Error-like lines use the error face; ordinary notices use notice.
  (define st2 (ui-notice st1 '("magicsh: warning: something failed")))
  (define nw2 (bottom-stack-ref (ui-state-stack st2) 'notices))
  (check-equal? (hash-ref (window-meta nw2) 'line-faces) '(notice error))
  (check-equal? (window-text nw2)
                "Done sleep 1\nmagicsh: warning: something failed")

  ;; Clearing notices hides the window again.
  (define st3 (ui-clear-notices st2))
  (check-false (ui-notices-open? st3))
  (check-equal? (ui-state-notices st3) '())
  (check-equal? (bottom-layout-window-rect (ui-state-layout st3) 'notices) #f))

(test-case "closing notices keeps the pushed-up input anchor like other panels"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60 #:anchor-row 13))
  (define before-top
    (input-layout-top-row (layout-input (ui-state-input st0))))
  (define st1 (ui-notice st0 '("error: boom")))
  (define open-top
    (input-layout-top-row (layout-input (ui-state-input st1))))
  (check-true (< open-top before-top))
  ;; Closing via C-w d shrinks the dock but does not snap the input back down.
  (define-values (st2 _c2 _e2) (close-window-key st1 ctx))
  (check-false (ui-notices-open? st2))
  (check-equal? (input-layout-top-row (layout-input (ui-state-input st2)))
                open-top)
  ;; C-l clear-notices follows the same rule.
  (define st3 (ui-notice st0 '("error: boom")))
  (define st4 (ui-clear-notices st3))
  (check-false (ui-notices-open? st4))
  (check-equal? (input-layout-top-row (layout-input (ui-state-input st4)))
                open-top))

(test-case "notices window height is capped and shows newest lines"
  (define-values (st0 _ctx _log)
    (make-test-ui default-display-profile #:rows 20 #:cols 60))
  (define lines (for/list ([i (in-range 9)]) (format "notice ~a" i)))
  (define st1 (ui-notice st0 lines))
  (define nw (bottom-stack-ref (ui-state-stack st1) 'notices))
  (check-true (window-visible? nw))
  ;; 6 content rows + 2 border rows.
  (check-equal? (window-preferred-height nw) (+ 2 notices-max-rows))
  ;; Top line skips the oldest 3 lines so the newest are visible.
  (check-equal? (window-top-line nw) (- (length lines) notices-max-rows))
  (define r (bottom-layout-window-rect (ui-state-layout st1) 'notices))
  (check-equal? (rect-h r) (+ 2 notices-max-rows)))

(test-case "generic close-window removes arbitrary bottom windows"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define extra
    (make-window 'extra 'document
                 #:text "extra body"
                 #:visible? #t #:focusable? #t
                 #:preferred-height 4
                 #:borders '(up right down left)))
  (define st1 (ui-state-add-bottom-window st0 extra #:position 'top))
  (check-true (window-visible? (bottom-stack-ref (ui-state-stack st1) 'extra)))
  (define-values (st2 _c2 _e2) (close-window-key st1 ctx))
  (check-false (bottom-stack-ref (ui-state-stack st2) 'extra)))

;; ── C-w d closes every window kind ────────────────────────────────────

(test-case "C-w d dismisses the topmost notices window from input focus"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st1 (type-text st0 ctx "echo hi"))
  (define st2 (ui-notice st1 '("error: boom")))
  (check-true (ui-notices-open? st2))
  (define-values (st3 _c3 _e3) (close-window-key st2 ctx))
  (check-false (ui-notices-open? st3))
  (check-equal? (ui-state-notices st3) '())
  (check-equal? (input-view-text (ui-state-input st3)) "echo hi")
  (check-equal? (ui-state-focus-id st3) 'input))

(test-case "C-w d closes focused notices and returns focus to input"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st1 (ui-notice st0 '("error: boom")))
  (define-values (st2 _c2 _e2) (press st1 ctx 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st2) 'notices)
  (define-values (st3 _c3 _e3) (close-window-key st2 ctx))
  (check-false (ui-notices-open? st3))
  (check-equal? (ui-state-focus-id st3) 'input))

(test-case "C-w d closes docs whether focused or not"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st1 (type-text st0 ctx "echo"))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  ;; focus stays input, C-w d still closes visible docs
  (define-values (st3 _c3 _e3) (close-window-key st2 ctx2))
  (check-false (ui-docs-open? st3))
  (check-equal? (input-view-text (ui-state-input st3)) "echo")

  ;; focused docs closes too and falls back to input
  (define-values (st4 ctx4 _e4) (query-docs st3 ctx2))
  (define-values (st5 _c5 _e5) (press st4 ctx4 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st5) 'docs)
  (define-values (st6 _c6 _e6) (close-window-key st5 ctx4))
  (check-false (ui-docs-open? st6))
  (check-equal? (ui-state-focus-id st6) 'input))

(test-case "C-w d closes completion window"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (check-false (ui-completion-open? st-typed))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (check-true (ui-completion-open? st1))
  (define-values (st2 _c2 _e2) (close-window-key st1 ctx))
  (check-false (ui-completion-open? st2))
  (check-equal? (input-view-text (ui-state-input st2)) "e"))

(test-case "unknown C-w second key cancels without inserting or closing"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define st1 (ui-notice st0 '("error: keep me")))
  (define-values (st2 ctx2 _e2) (press st1 ctx #\w ctrl-mods))
  (check-equal? (ui-state-key-prefix st2) 'c-w)
  (define-values (st3 _c3 _e3) (press st2 ctx2 #\a no-mods))
  (check-equal? (ui-state-key-prefix st3) #f)
  (check-equal? (input-view-text (ui-state-input st3)) "")
  (check-true (ui-notices-open? st3)))

(test-case "C-w d is a no-op when no bottom window is visible"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define st1 (type-text st0 ctx "x"))
  (define-values (st2 _c2 _e2) (close-window-key st1 ctx))
  (check-equal? (input-view-text (ui-state-input st2)) "x")
  (check-false (ui-notices-open? st2))
  (check-false (ui-docs-open? st2))
  (check-false (ui-completion-open? st2)))
