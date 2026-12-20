#lang racket

;;; Tests for multi-window state, focus navigation/hit-testing, bottom
;;; completion document display, and focus-bound input dispatch.

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/ui/geometry.rkt"
         "../magicsh/ui/window.rkt"
         "../magicsh/ui/focus.rkt"
         "../magicsh/ui/completion.rkt"
         "../magicsh/ui/state.rkt"
         "../magicsh/ui/context.rkt"
         "../magicsh/ui/controller.rkt"
         "../magicsh/ui/default-view.rkt"
         "../magicsh/ui/input-view.rkt"
         "../magicsh/ui/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (press st ctx key [mods no-mods])
  (define-values (s c e) (ui-handle-key st ctx key mods))
  (values s c e))

;; ── pure window + focus model ─────────────────────────────────────────

(test-case "window-state stacking, hit-testing, focusability and fallback"
  (define input-w
    (make-window 'input 'input (rect 0 0 40 12)
                 #:depth 0 #:visible? #t #:focusable? #t))
  (define completion-w
    (make-window 'completion 'completion (rect 0 9 40 3)
                 #:depth 10 #:visible? #t #:focusable? #t
                 #:borders '(up right down left)
                 #:content empty-completion-state))
  (define ws (make-window-state (list input-w completion-w) 'input))
  (check-equal? (window-state-focus ws) 'input)
  (check-equal? (window-state-ids ws) '(input completion))
  ;; content rect insets by present borders
  (define cr (window-content-rect completion-w))
  (check-equal? (list (rect-x cr) (rect-y cr) (rect-w cr) (rect-h cr))
                '(1 10 38 1))
  ;; topmost hit wins: completion sits over the bottom rows
  (check-equal? (focus-window-at ws 10 5) 'completion)
  (check-equal? (focus-window-at ws 2 5) 'input)
  (check-false (focus-window-at ws 30 100))
  ;; hidden windows are not focusable/hit-visible
  (define hidden-ws* (window-state-update ws 'completion (λ (w) (window-set-visible w #f))))
  (check-not-equal? (focus-window-at hidden-ws* 10 5) 'completion)
  (check-equal? (window-state-set-focus ws 'completion) (struct-copy window-state ws [focus 'completion]))
  ;; invalid / hidden target is a no-op
  (check-equal? (window-state-set-focus ws 'nope) ws)
  (check-equal? (window-state-set-focus hidden-ws* 'completion) hidden-ws*)
  ;; hiding the focused window falls back to the next focusable visible one
  (define focused-completion (window-state-set-focus ws 'completion))
  (define closed (window-state-update focused-completion 'completion
                                      (λ (w) (window-set-visible w #f))))
  (check-equal? (window-state-focus closed) 'input))

(test-case "focus neighbor navigation and cycle"
  (define input-w
    (make-window 'input 'input (rect 0 0 40 12)
                 #:depth 0 #:visible? #t #:focusable? #t))
  (define completion-w
    (make-window 'completion 'completion (rect 0 9 40 3)
                 #:depth 10 #:visible? #t #:focusable? #t))
  (define ws (make-window-state (list input-w completion-w) 'input))
  (check-equal? (focus-neighbor ws 'input 'down) 'completion)
  (check-equal? (focus-neighbor ws 'completion 'up) 'input)
  (check-false (focus-neighbor ws 'input 'up))
  (check-false (focus-neighbor ws 'input 'left))
  ;; list-order cycling toggles between the two windows
  (check-equal? (focus-cycle ws 1) 'completion)
  (define ws2 (window-state-set-focus ws 'completion))
  (check-equal? (focus-cycle ws2 1) 'input)
  (check-equal? (focus-cycle ws2 -1) 'input)
  ;; side-by-side tiled windows navigate left/right
  (define left-w (make-window 'left 'doc (rect 0 0 20 10)
                              #:visible? #t #:focusable? #t))
  (define right-w (make-window 'right 'doc (rect 20 0 20 10)
                               #:visible? #t #:focusable? #t))
  (define ws3 (make-window-state (list left-w right-w) 'left))
  (check-equal? (focus-neighbor ws3 'left 'right) 'right)
  (check-equal? (focus-neighbor ws3 'right 'left) 'left))

;; ── pure completion model/display ─────────────────────────────────────

(test-case "completion prefix/filter/window/layout are pure"
  (define-values (p s) (completion-prefix-at "echo ec" 7 'shell))
  (check-equal? p "ec")
  (check-equal? s 5)
  (define sexp-line "  (sh-cmd \"foo")
  (define-values (p2 s2)
    (completion-prefix-at sexp-line (string-length sexp-line) 'sexp))
  (check-equal? p2 "foo")
  (check-equal? s2 11)
  (define cands (completion-filter '("echo" "eval" "exit" "export" "cd") "e"))
  (check-equal? cands '("echo" "eval" "exit" "export"))
  (check-true (completion-has-other? cands "e"))
  (check-false (completion-has-other? '("echo") "echo"))
  ;; scroll window follows selection like edit-tui completion-display
  (check-equal? (call-with-values (λ () (visible-window 10 3 3 0)) list) '(1 4))
  (check-equal? (call-with-values (λ () (visible-window 10 2 3 3)) list) '(2 5))
  (check-equal? (call-with-values (λ () (visible-window 10 9 3 0)) list) '(7 10))
  (define doc (layout-completion-document cands 3 8 2 0))
  (check-equal? (map string-trim (completion-document-lines doc)) '("exit" "export"))
  (check-equal? (completion-document-scroll-start doc) 2)
  (check-equal? (completion-document-cursor-row doc) 1)
  (check-equal? (completion-document-faces doc)
                '(completion completion-selected))
  ;; bottom dock geometry
  (define wr (completion-window-rect 12 40 #t 4))
  (check-equal? (list (rect-x wr) (rect-y wr) (rect-w wr) (rect-h wr))
                '(0 6 40 6)))

;; ── integrated UI: bottom completion document + focus-bound input ─────

(test-case "typing opens bottom completion document and keys interact"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st1 (type-text st0 ctx "e"))
  (define cs (ui-state-completion st1))
  (check-true (completion-state-open? cs))
  (check-equal? (completion-state-candidates cs)
                '("echo" "eval" "exit" "export"))
  (check-equal? (ui-state-focus-id st1) 'input)
  (define cw (window-state-ref (ui-state-windows st1) 'completion))
  (check-true (window-visible? cw))
  (define cr (window-rect cw))
  (check-equal? (rect-y cr) (- 12 (rect-h cr)))
  (check-equal? (rect-w cr) 60)
  ;; rendered screen has the bottom border/content and keeps input cursor
  (define scr (ui-render st1 ctx))
  (check-true (string-contains? (screen-text scr) "echo"))
  (check-equal? (cursor-row (screen-primary-cursor scr)) 0)
  ;; Down/Tab/Up move selection while text/focus stay put
  (define-values (st2 _c2 _e2) (press st1 ctx 'down))
  (check-equal? (completion-state-index (ui-state-completion st2)) 1)
  (check-equal? (input-view-text (ui-state-input st2)) "e")
  (check-equal? (ui-state-focus-id st2) 'input)
  (define-values (st3 _c3 _e3) (press st2 ctx 'tab))
  (check-equal? (completion-state-index (ui-state-completion st3)) 2)
  (define-values (st4 _c4 _e4) (press st3 ctx 'up))
  (check-equal? (completion-state-index (ui-state-completion st4)) 1)
  ;; Enter accepts candidate, closes document, and returns to input focus
  (define-values (st5 _c5 _e5) (press st4 ctx 'enter))
  (check-equal? (input-view-text (ui-state-input st5)) "eval")
  (check-false (completion-state-open? (ui-state-completion st5)))
  (check-false (window-visible? (window-state-ref (ui-state-windows st5) 'completion)))
  (check-equal? (ui-state-focus-id st5) 'input))

(test-case "completion escape closes document without cancelling input"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st1 (type-text st0 ctx "e"))
  (check-true (completion-state-open? (ui-state-completion st1)))
  (define-values (st2 _c2 _e2) (press st1 ctx 'escape))
  (check-false (completion-state-open? (ui-state-completion st2)))
  (check-equal? (input-view-text (ui-state-input st2)) "e")
  ;; a second escape reaches the global cancel command and clears input
  (define-values (st3 _c3 _e3) (press st2 ctx 'escape))
  (check-equal? (input-view-text (ui-state-input st3)) ""))

(test-case "focus can be moved to completion window and keys follow focus"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st1 (type-text st0 ctx "e"))
  ;; directional focus API: input -> bottom completion
  (define-values (st2 ctx2 _e2) (ui-focus-move st1 ctx 'down))
  (check-equal? (ui-state-focus-id st2) 'completion)
  ;; focused completion renders cursor on selected candidate row
  (define scr (ui-render st2 ctx2))
  (define cur (screen-primary-cursor scr))
  (check-true (cursor? cur))
  (define cw (window-state-ref (ui-state-windows st2) 'completion))
  (check-true (>= (cursor-row cur) (rect-y (window-rect cw))))
  ;; completion-layer keymap: Tab moves selection (does not insert spaces)
  (define-values (st3 _c3 _e3) (press st2 ctx2 'tab))
  (check-equal? (completion-state-index (ui-state-completion st3)) 1)
  (check-equal? (input-view-text (ui-state-input st3)) "e")
  ;; printable key while completion focused returns to input and types
  (define-values (st4 _c4 _e4) (press st3 ctx2 #\c))
  (check-equal? (input-view-text (ui-state-input st4)) "ec")
  (check-equal? (ui-state-focus-id st4) 'input)
  ;; C-o focuses completion directly; closing falls focus back to input
  (define-values (st5 ctx5 _e5) (ui-focus-window st1 ctx 'completion))
  (check-equal? (ui-state-focus-id st5) 'completion)
  (define-values (st6 _c6 _e6) (press st5 ctx5 'escape))
  (check-equal? (ui-state-focus-id st6) 'input)
  (check-false (completion-state-open? (ui-state-completion st6))))

(test-case "focus resize keeps completion docked at bottom"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st1 (type-text st0 ctx "e"))
  (define st2 (ui-resize st1 8 50))
  (define cw (window-state-ref (ui-state-windows st2) 'completion))
  (check-equal? (rect-w (window-rect cw)) 50)
  (check-equal? (rect-y (window-rect cw)) (- 8 (rect-h (window-rect cw))))
  (check-equal? (rect-w (window-rect (window-state-ref (ui-state-windows st2) 'input))) 50)
  (check-true (window-visible? cw))
  (check-true (completion-state-open? (ui-state-completion st2))))

(test-case "bottom completion tiles above input and pushes history up"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:anchor-row 7))
  (define before-origin
    (input-layout-scroll-origin (layout-input (ui-state-input st0))))
  (define st1 (type-text st0 ctx "e"))
  (define inw (window-state-ref (ui-state-windows st1) 'input))
  (define cw (window-state-ref (ui-state-windows st1) 'completion))
  (define ir (window-rect inw))
  (define cr (window-rect cw))
  ;; tiled: input area ends where the bottom completion dock begins;
  ;; completion reaches the physical terminal bottom.
  (check-equal? (rect-bottom ir) (rect-y cr))
  (check-equal? (rect-bottom cr) 8)
  (check-equal? (rect-w ir) 40)
  (check-equal? (rect-w cr) 40)
  (check-true (< (rect-h ir) 8))
  ;; input cursor stays inside the input tile, never under the completion dock
  (define layout1 (layout-input (ui-state-input st1)))
  (define cursor-row (terminal-point-row (input-layout-cursor-terminal layout1)))
  (check-true (and (>= cursor-row (rect-y ir)) (< cursor-row (rect-bottom ir))))
  (check-true (< cursor-row (rect-y cr)))
  ;; opening the dock moved scroll-origin upward; the controller emitted the
  ;; matching scroll-up! capability so terminal history shifts up instead of
  ;; being overwritten by the bottom window.
  (define after-origin (input-layout-scroll-origin layout1))
  (define delta (- before-origin after-origin))
  (check-true (positive? delta))
  (define scrolls
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'scroll-up)))
      x))
  (check-not-false (member (list 'scroll-up delta) scrolls))
  ;; closing the dock restores the full-height input window, but the input
  ;; stays at the pushed-up row instead of snapping back to the old bottom
  ;; anchor (which would leave blank history rows behind).
  (define-values (st2 ctx2 _e2) (press st1 ctx 'escape))
  (define inw2 (window-state-ref (ui-state-windows st2) 'input))
  (check-equal? (rect-h (window-rect inw2)) 8)
  (check-false (window-visible?
                (window-state-ref (ui-state-windows st2) 'completion)))
  (define layout2 (layout-input (ui-state-input st2)))
  (check-equal? (input-layout-top-row layout2)
                (input-layout-top-row layout1))
  ;; reopening the dock does not scroll again: the needed space is already
  ;; represented by the live input position.
  (define scroll-count-before
    (length (for/list ([x (in-list (log-items log))]
                       #:when (and (pair? x) (eq? (car x) 'scroll-up)))
             x)))
  (define-values (st3 _c3 _e3)
    (ui-handle-key st2 ctx2 #\o (tui:mods #t #f #f)))
  (check-true (completion-state-open? (ui-state-completion st3)))
  (check-equal? (length (for/list ([x (in-list (log-items log))]
                                   #:when (and (pair? x) (eq? (car x) 'scroll-up)))
                          x))
                scroll-count-before))
