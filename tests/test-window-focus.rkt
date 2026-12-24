#lang racket

;;; Tests for the core display structure:
;;;   * unified bottom window = editor-state view + infinite edit world
;;;   * bottom stack: vertical layers + horizontal weighted splits
;;;   * tiled layout (input area above stack, no overlap, min 1 input row)
;;;   * pure focus hit-testing / navigation / cycling
;;;   * completion app projected onto a generic bottom window
;;;   * generic document window view scrolling (core does not edit documents)

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/core/window.rkt"
         "../magicsh/ui/core/stack.rkt"
         "../magicsh/ui/core/focus.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/render/frame.rkt"
         "../magicsh/ui/render/op.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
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

(define (win id [text ""] [h 3] [visible? #t] [focusable? #t])
  (make-window id 'document
               #:text text
               #:preferred-height h
               #:visible? visible?
               #:focusable? focusable?
               #:borders '(up right down left)
               #:face 'window-border))

;; ── unified window: view + infinite edit world ────────────────────────

(test-case "window is a view over an infinite editor document"
  (define w (win 'doc "one\ntwo\nthree\nfour\nfive" 5))
  (check-equal? (window-text w) "one\ntwo\nthree\nfour\nfive")
  (check-equal? (window-line-count w) 5)
  ;; cursor movement + ensure-cursor-visible updates view offsets only
  (define w2 (window-set-point w 4 0))
  (check-equal? (call-with-values (λ () (window-cursor-position w2)) list) '(4 0))
  (define w3 (window-ensure-cursor-visible w2 2))
  (check-equal? (window-top-line w3) 3)
  ;; view scroll clamps within document range
  (check-equal? (window-top-line (window-clamp-view (window-scroll w 99) 2)) 3)
  (check-equal? (window-left-column (window-scroll w 0 5)) 5)
  ;; document edits extend the unbounded world
  (define w4 (window-insert-text (window-set-point w 0 3) "!"))
  (check-equal? (window-text w4) "one!\ntwo\nthree\nfour\nfive")
  ;; content rect removes present borders
  (define cr (window-content-rect w (rect 2 3 10 5)))
  (check-equal? (list (rect-x cr) (rect-y cr) (rect-w cr) (rect-h cr))
                '(3 4 8 3)))

;; ── bottom stack: layers, splits, weights, layout ─────────────────────

(test-case "bottom stack layers and weighted horizontal splits"
  (define a (win 'a "a" 4))
  (define b (win 'b "b" 4))
  (define top (win 'top "t" 2))
  (define row (make-bottom-layer 'row (list a b) #:height 4 #:weights '(1 2)))
  (define layer2 (make-bottom-layer 'upper (list top)))
  (define stack (make-bottom-stack (list layer2 row) 'input))
  (check-equal? (map bottom-layer-id (bottom-stack-layers stack))
                '(upper row))
  (check-equal? (bottom-stack-window-ids stack) '(top a b))
  ;; auto height uses preferred-height max (top -> 2)
  (define sl (layout-bottom-stack stack (rect 0 0 40 12)))
  (check-equal? (bottom-layout-total-height sl) 6)
  (check-equal? (bottom-layout-input-rect sl) (rect 0 0 40 6))
  (check-equal? (bottom-layout-stack-rect sl) (rect 0 6 40 6))
  (check-equal? (bottom-layout-layer-rect sl 'upper) (rect 0 6 40 2))
  (define row-rect (bottom-layout-layer-rect sl 'row))
  (check-equal? row-rect (rect 0 8 40 4))
  ;; weights 1:2 split 40 columns into 13 + 27
  (define ar (bottom-layout-window-rect sl 'a))
  (define br (bottom-layout-window-rect sl 'b))
  (check-equal? ar (rect 0 8 13 4))
  (check-equal? br (rect 13 8 27 4))
  (check-equal? (+ (rect-w ar) (rect-w br)) (rect-w row-rect))
  (check-equal? (rect-bottom (bottom-layout-input-rect sl))
                (rect-y (bottom-layout-stack-rect sl))))

(test-case "stack add/split/remove/update and hidden windows"
  (define a (win 'a "a" 3))
  (define b (win 'b "b" 3))
  (define c (win 'c "c" 3))
  (define s0 (make-bottom-stack (list (make-bottom-layer 'main (list a))) 'input))
  (define s1 (bottom-stack-split-window s0 'a b #:side 'right #:weight 3))
  (check-equal? (bottom-stack-window-ids s1) '(a b))
  (define sl1 (layout-bottom-stack s1 (rect 0 0 40 10)))
  (check-equal? (rect-w (bottom-layout-window-rect sl1 'a)) 10)
  (check-equal? (rect-w (bottom-layout-window-rect sl1 'b)) 30)
  ;; split left inserts before target
  (define s2 (bottom-stack-split-window s1 'a c #:side 'left #:weight 1))
  (check-equal? (bottom-stack-window-ids s2) '(c a b))
  ;; update weight
  (define s3 (bottom-stack-set-window-weight s2 'c 2))
  (define sl3 (layout-bottom-stack s3 (rect 0 0 60 10)))
  ;; c:2, a:1, b:3 total 6 => 20 / 10 / 30
  (check-equal? (map (λ (id) (rect-w (bottom-layout-window-rect sl3 id)))
                     '(c a b))
                '(20 10 30))
  ;; add vertical layer on top and bottom
  (define d (win 'd "d" 2))
  (define s4 (bottom-stack-add-layer-top s3 (make-bottom-layer 'top (list d))))
  (define s5 (bottom-stack-add-layer-bottom s4 (make-bottom-layer 'bottom (list (win 'e "e" 2)))))
  (check-equal? (map bottom-layer-id (bottom-stack-layers s5))
                '(top main bottom))
  ;; hidden window skipped; remaining window takes the full layer width
  (define s6* (bottom-stack-update-window s1 'a (λ (w) (window-set-visible w #f))))
  (define sl6 (layout-bottom-stack s6* (rect 0 0 40 10)))
  (check-equal? (bottom-layout-window-rect sl6 'a) #f)
  (check-equal? (bottom-layout-window-rect sl6 'b) (rect 0 7 40 3))
  ;; remove focused window falls back to input
  (define f (bottom-stack-set-focus s1 'b))
  (check-equal? (bottom-stack-focus-id f) 'b)
  (define r (bottom-stack-remove-window f 'b))
  (check-equal? (bottom-stack-focus-id r) 'input))

(test-case "stack overflow keeps bottom layers and reserves one input row"
  (define (layer id h)
    (make-bottom-layer id (list (win id "x" h)) #:height h))
  (define stack*
    (make-bottom-stack
     (list (layer 'top 5) (layer 'mid 5) (layer 'bottom 5))
     'input))
  (define sl (layout-bottom-stack stack* (rect 0 0 30 8)))
  (check-equal? (bottom-layout-total-height sl) 7)
  (check-equal? (rect-h (bottom-layout-input-rect sl)) 1)
  (check-equal? (bottom-layout-layer-rect sl 'top) #f)
  (check-equal? (bottom-layout-layer-rect sl 'mid) (rect 0 1 30 2))
  (check-equal? (bottom-layout-layer-rect sl 'bottom) (rect 0 3 30 5)))

(test-case "responsive layer heights scale by ratio with min/max bounds"
  (define w (win 'panel "x" 10))
  (define stack*
    (make-bottom-stack
     (list (make-bottom-layer 'panel-layer (list w)
                              #:height-ratio 0.4
                              #:min-height 3
                              #:max-height 8))
     'input))
  (define (layer-height rows)
    (define sl (layout-bottom-stack stack* (rect 0 0 30 rows)))
    (define r (bottom-layout-layer-rect sl 'panel-layer))
    (and r (rect-h r)))
  ;; 40% of rows, capped by preferred-height 10 and explicit max-height 8.
  (check-equal? (layer-height 40) 8)
  (check-equal? (layer-height 10) 4)
  ;; Explicit min-height prevents excessive shrinking on tiny terminals.
  (check-equal? (layer-height 4) 3)
  ;; Input always keeps at least one row.
  (define sl4 (layout-bottom-stack stack* (rect 0 0 30 4)))
  (check-equal? (rect-h (bottom-layout-input-rect sl4)) 1)
  ;; Invalid sizing policies are rejected early.
  (check-exn exn:fail?
             (λ () (make-bottom-layer 'bad (list w) #:height-ratio 0)))
  (check-exn exn:fail?
             (λ () (make-bottom-layer 'bad (list w)
                                      #:min-height 5 #:max-height 2))))

;; ── pure focus logic ──────────────────────────────────────────────────

(test-case "focus order and cycle follow input + bottom-stack order"
  (define a (win 'a "a" 4))
  (define b (win 'b "b" 4))
  (define stack
    (make-bottom-stack
     (list (make-bottom-layer 'row (list a b) #:height 4 #:weights '(1 1)))
     'input))
  (define layout (layout-bottom-stack stack (rect 0 0 40 12)))
  (check-equal? (focus-order stack layout) '(input a b))
  ;; cycle: input -> a -> b -> input
  (check-equal? (focus-cycle stack layout 1) 'a)
  (define s1 (bottom-stack-set-focus stack 'a))
  (check-equal? (focus-cycle s1 layout 1) 'b)
  (define s2 (bottom-stack-set-focus stack 'b))
  (check-equal? (focus-cycle s2 layout 1) 'input)
  ;; reverse cycle
  (check-equal? (focus-cycle stack layout -1) 'b)
  ;; hidden/nonfocusable window cannot take focus and is skipped in the order
  (define hidden
    (bottom-stack-update-window stack 'b (λ (w) (window-set-visible w #f))))
  (define hidden-layout (layout-bottom-stack hidden (rect 0 0 40 12)))
  (check-equal? (bottom-stack-set-focus hidden 'b) hidden)
  (check-equal? (focus-order hidden hidden-layout) '(input a))
  (check-equal? (focus-cycle hidden hidden-layout 1) 'a)
  (define not-focusable
    (bottom-stack-update-window stack 'b (λ (w) (window-set-focusable w #f))))
  (check-equal? (focus-order not-focusable layout) '(input a))
  (check-equal? (bottom-stack-set-focus stack 'b) s2))

;; ── pure completion model/display (app projection helpers) ────────────

(test-case "completion prefix/filter/window/layout helpers are pure"
  (define-values (p s) (completion-prefix-at "echo ec" 7 'shell))
  (check-equal? p "ec")
  (check-equal? s 5)
  (define repl-line "  (sh-cmd \"foo")
  (define-values (p2 s2)
    (completion-prefix-at repl-line (string-length repl-line) 'repl))
  (check-equal? p2 "foo")
  (check-equal? s2 11)
  (define cands (completion-filter '("echo" "eval" "exit" "export" "cd") "e"))
  (check-equal? cands '("echo" "eval" "exit" "export"))
  (check-true (completion-has-other? cands "e"))
  (check-false (completion-has-other? '("echo") "echo"))
  (check-equal? (call-with-values (λ () (completion-visible-window 10 3 3 0)) list) '(1 4))
  (check-equal? (call-with-values (λ () (completion-visible-window 10 2 3 3)) list) '(2 5))
  (check-equal? (call-with-values (λ () (completion-visible-window 10 9 3 0)) list) '(7 10))
  (define cs (completion-update-state empty-completion-state cands "e" 0 0 1))
  (check-equal? (completion-preferred-height cs) 6)
  (check-equal? (completion-line-faces cs)
                '(completion-selected completion completion completion))
  (define cs2 (completion-move-state cs 2 2))
  (check-equal? (completion-state-index cs2) 2)
  (check-equal? (completion-state-scroll-start cs2) 1))

;; ── integrated UI: completion as a normal bottom window ───────────────

(test-case "typing opens bottom completion window and keys interact"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (check-false (ui-completion-open? st-typed))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (define cs (ui-state-completion st1))
  (check-true (completion-state-open? cs))
  (check-equal? (completion-state-candidates cs)
                '("e" "echo" "eval" "exec" "exit" "export"
                  "elif" "else" "esac"))
  (check-equal? (ui-state-focus-id st1) 'input)
  (define layout (ui-state-layout st1))
  (define cw (bottom-stack-ref (ui-state-stack st1) 'completion))
  (check-true (window-visible? cw))
  (check-false (window-show-cursor? cw))
  (check-equal? (window-text cw)
                "e\necho\neval\nexec\nexit\nexport\nelif\nelse\nesac")
  (check-equal? (call-with-values (λ () (window-cursor-position cw)) list) '(0 0))
  (define cr (bottom-layout-window-rect layout 'completion))
  (define ir (bottom-layout-input-rect layout))
  (check-equal? (rect-bottom ir) (rect-y cr))
  (check-equal? (rect-w cr) 60)
  ;; rendered screen has completion content + thin borders, input cursor row 0
  (define scr (ui-render st1 ctx))
  (check-true (string-contains? (screen-text scr) "echo"))
  (check-true (string-contains? (screen-text scr) "┌"))
  (check-true (string-contains? (screen-text scr) "─"))
  (check-true (string-contains? (screen-text scr) "│"))
  (check-equal? (cursor-row (screen-primary-cursor scr)) 0)
  ;; First candidate is the typed prefix itself; Enter accepts it unchanged.
  (define-values (stp _cp _ep) (press st1 ctx 'enter))
  (check-equal? (input-view-text (ui-state-input stp)) "e")
  (check-false (completion-state-open? (ui-state-completion stp)))
  ;; Down/Tab/Up move selection and update unified window cursor
  (define-values (st2 _c2 _e2) (press st1 ctx 'down))
  (check-equal? (completion-state-index (ui-state-completion st2)) 1)
  (check-equal? (call-with-values
                 (λ () (window-cursor-position
                        (bottom-stack-ref (ui-state-stack st2) 'completion)))
                 list)
                '(1 0))
  (check-equal? (input-view-text (ui-state-input st2)) "e")
  (define-values (st3 _c3 _e3) (press st2 ctx 'tab))
  (check-equal? (completion-state-index (ui-state-completion st3)) 2)
  (define-values (st4 _c4 _e4) (press st3 ctx 'up))
  (check-equal? (completion-state-index (ui-state-completion st4)) 1)
  ;; Enter accepts candidate, closes document, returns focus to input
  (define-values (st5 _c5 _e5) (press st4 ctx 'enter))
  (check-equal? (input-view-text (ui-state-input st5)) "echo")
  (check-false (completion-state-open? (ui-state-completion st5)))
  (check-false (window-visible?
                (bottom-stack-ref (ui-state-stack st5) 'completion)))
  (check-equal? (ui-state-focus-id st5) 'input))

(test-case "completion escape closes window without cancelling input"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (check-false (ui-completion-open? st-typed))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (check-true (completion-state-open? (ui-state-completion st1)))
  (define-values (st2 _c2 _e2) (press st1 ctx 'escape))
  (check-false (completion-state-open? (ui-state-completion st2)))
  (check-equal? (input-view-text (ui-state-input st2)) "e")
  (define-values (st3 _c3 _e3) (press st2 ctx 'escape))
  (check-equal? (input-view-text (ui-state-input st3)) ""))

(test-case "focus moves to completion window; keys follow focus"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (define-values (st2 ctx2 _e2)
    (ui-handle-key st1 ctx 'down (tui:mods #t #f #f)))
  (check-equal? (ui-state-focus-id st2) 'completion)
  (define scr (ui-render st2 ctx2))
  ;; Completion never shows a window cursor (and hides the terminal cursor
  ;; while it owns focus).
  (check-false (screen-primary-cursor scr))
  ;; completion-layer keymap: Tab moves selection, does not insert spaces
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

(test-case "bottom completion tiles above input and pushes history up"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:anchor-row 7))
  (define before-origin
    (input-layout-scroll-origin (layout-input (ui-state-input st0))))
  (define st-typed (type-text st0 ctx "e"))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (define layout (ui-state-layout st1))
  (define ir (bottom-layout-input-rect layout))
  (define cr (bottom-layout-window-rect layout 'completion))
  (check-equal? (rect-bottom ir) (rect-y cr))
  (check-equal? (rect-bottom cr) 8)
  (check-equal? (rect-w ir) 40)
  (check-equal? (rect-w cr) 40)
  (check-true (< (rect-h ir) 8))
  (define layout1 (layout-input (ui-state-input st1)))
  (define cursor-row (terminal-point-row (input-layout-cursor-terminal layout1)))
  (check-true (and (>= cursor-row (rect-y ir)) (< cursor-row (rect-bottom ir))))
  (check-true (< cursor-row (rect-y cr)))
  (define after-origin (input-layout-scroll-origin layout1))
  (define delta (- before-origin after-origin))
  (check-true (positive? delta))
  (define scrolls
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'scroll-up)))
      x))
  (check-not-false (member (list 'scroll-up delta) scrolls))
  ;; closing dock restores full input height but keeps pushed-up anchor
  (define-values (st2 ctx2 _e2) (press st1 ctx 'escape))
  (define layout2 (ui-state-layout st2))
  (check-equal? (rect-h (bottom-layout-input-rect layout2)) 8)
  (check-equal? (input-layout-top-row (layout-input (ui-state-input st2)))
                (input-layout-top-row layout1))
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

(test-case "resize re-tiles completion dock and input area"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (define st2 (ui-resize st1 8 50))
  (define layout (ui-state-layout st2))
  (define cr (bottom-layout-window-rect layout 'completion))
  (define ir (bottom-layout-input-rect layout))
  (check-equal? (rect-w cr) 50)
  (check-equal? (rect-y cr) (- 8 (rect-h cr)))
  (check-equal? (rect-w ir) 50)
  (check-equal? (rect-bottom ir) (rect-y cr))
  (check-true (completion-state-open? (ui-state-completion st2))))

(test-case "bottom dock resizes responsively with terminal height"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 30 #:cols 60))
  (define st-typed (type-text st0 ctx "e"))
  (define-values (st1 _ct _et) (press st-typed ctx 'tab no-mods))
  (define (completion-height st)
    (define r (bottom-layout-window-rect (ui-state-layout st) 'completion))
    (and r (rect-h r)))
  (define tall-h (completion-height st1))
  (define st2 (ui-resize st1 12 60))
  (define short-h (completion-height st2))
  (define st3 (ui-resize st1 4 60))
  (define tiny-h (completion-height st3))
  ;; Preferred-height (6 candidates + borders = 8) is the cap; shrinking the
  ;; terminal proportionally shrinks the dock, bottoming out at min-height 3.
  (check-equal? tall-h 8)
  (check-equal? short-h 5)
  (check-equal? tiny-h 3)
  (check-true (< short-h tall-h))
  (check-true (< tiny-h short-h))
  (check-equal? (rect-h (bottom-layout-input-rect (ui-state-layout st3))) 1))

;; ── generic document window: core layout/focus/view scrolling only ────

(test-case "generic document window renders and can be focused/scrolled"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 14 #:cols 40))
  (define doc
    (make-window 'docview 'document
                 #:text "line1\nline2\nline3\nline4\nline5"
                 #:preferred-height 4
                 #:borders '(up right down left)
                 #:face 'window-border))
  ;; add as a bottom layer (above the hidden completion/docs layers)
  (define st1 (ui-state-add-bottom-window st0 doc #:position 'top))
  (define layout1 (ui-state-layout st1))
  (define ir1 (bottom-layout-input-rect layout1))
  (define dr1 (bottom-layout-window-rect layout1 'docview))
  (check-equal? (rect-h dr1) 4)
  (check-equal? (rect-bottom ir1) (rect-y dr1))
  (check-equal? (rect-bottom dr1) 14)
  ;; generic renderer draws document lines from the unified editor world
  (define scr1 (ui-render st1 ctx))
  (check-true (string-contains? (screen-text scr1) "line1"))
  (check-true (string-contains? (screen-text scr1) "┌"))
  ;; Ctrl+Down cycles focus from input to the bottom window in stack order
  (define ctrl-mods (tui:mods #t #f #f))
  (define-values (st2 ctx2 _e2)
    (ui-handle-key st1 ctx 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st2) 'docview)
  ;; PgDn scrolls the view only; document text is unchanged
  (define-values (st3 _c3 _e3) (ui-handle-key st2 ctx2 'pagedown no-mods))
  (define dw3 (bottom-stack-ref (ui-state-stack st3) 'docview))
  (check-true (> (window-top-line dw3) 0))
  (check-equal? (window-text dw3) "line1\nline2\nline3\nline4\nline5")
  (define scr3 (ui-render st3 ctx2))
  (check-true (string-contains? (screen-text scr3) "line3"))
  ;; horizontal view scroll
  (define-values (st4 _c4 _e4) (ui-handle-key st3 ctx2 'right no-mods))
  (define dw4 (bottom-stack-ref (ui-state-stack st4) 'docview))
  (check-equal? (window-left-column dw4) 1)
  ;; Ctrl+Up moves focus back to input (stack-order reverse)
  (define-values (st5 _c5 _e5)
    (ui-handle-key st4 ctx2 'up ctrl-mods))
  (check-equal? (ui-state-focus-id st5) 'input))

(test-case "bottom window cursor visibility is optional"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 40))
  (define (cursor-window id)
    (make-window id 'document
                 #:text "one\ntwo\nthree"
                 #:preferred-height 5
                 #:borders '(up right down left)
                 #:face 'window-border))
  (check-true (window-show-cursor? (cursor-window 'cur)))
  (check-false (window-show-cursor? (window-set-show-cursor (cursor-window 'cur) #f)))
  (check-false (window-show-cursor?
                (make-window 'cursorless 'document
                             #:text "one" #:show-cursor? #f)))
  (define st1 (ui-state-add-bottom-window st0 (cursor-window 'cur) #:position 'top))
  (define-values (st2 ctx2 _e2) (ui-focus-window st1 ctx 'cur))
  (define scr2 (ui-render st2 ctx2))
  (define cur2 (screen-primary-cursor scr2))
  (check-true (cursor? cur2))
  (define cr (bottom-layout-window-rect (ui-state-layout st2) 'cur))
  (check-true (>= (cursor-row cur2) (rect-y cr)))
  ;; disabling the window cursor removes the primary cursor and emits hide.
  (define st3
    (ui-state-update-window st2 'cur (λ (w) (window-set-show-cursor w #f))))
  (define scr3 (ui-render st3 ctx2))
  (check-false (screen-primary-cursor scr3))
  (define ops3 (render-frame-ops scr2 scr3 0 0))
  (check-true (ormap (λ (o) (eq? (op-kind o) 'cursor-hide)) ops3))
  ;; returning focus to input restores the cursor and emits show.
  (define-values (st4 ctx4 _e4) (ui-focus-window st3 ctx2 'input))
  (define scr4 (ui-render st4 ctx4))
  (check-true (cursor? (screen-primary-cursor scr4)))
  (define ops4 (render-frame-ops scr3 scr4 0 0))
  (check-true (ormap (λ (o) (eq? (op-kind o) 'cursor-show)) ops4)))

(test-case "UI stack API stacks vertically and splits horizontally"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define d1 (win 'd1 "d1" 4))
  (define d2 (win 'd2 "d2" 4))
  (define st1 (ui-state-add-bottom-window st0 d1 #:position 'top))
  (define st2 (ui-state-split-window st1 'd1 d2 #:side 'right #:weight 3))
  (define layout (ui-state-layout st2))
  (define r1 (bottom-layout-window-rect layout 'd1))
  (define r2 (bottom-layout-window-rect layout 'd2))
  (check-equal? (rect-h r1) 4)
  (check-equal? (rect-y r1) (rect-y r2))
  (check-equal? (rect-x r1) 0)
  (check-equal? (rect-x r2) (rect-w r1))
  ;; weights 1:3 over 60 cols => 15 / 45
  (check-equal? (rect-w r1) 15)
  (check-equal? (rect-w r2) 45)
  ;; second layer stacks vertically above first
  (define d3 (win 'd3 "d3" 3))
  (define st3 (ui-state-add-bottom-window st2 d3 #:position 'top))
  (define layout3 (ui-state-layout st3))
  (define r3 (bottom-layout-window-rect layout3 'd3))
  (check-equal? (rect-h r3) 3)
  (check-equal? (rect-bottom r3) (rect-y r1))
  (define ir3 (bottom-layout-input-rect layout3))
  (check-equal? (rect-bottom ir3) (rect-y r3))
  ;; hide/remove updates geometry
  (define st4 (ui-state-set-window-visible st3 'd3 #f))
  (check-equal? (bottom-layout-window-rect (ui-state-layout st4) 'd3) #f)
  (define st5 (ui-state-remove-window st4 'd2))
  (check-equal? (bottom-stack-window-ids (ui-state-stack st5))
                '(d3 d1 notices docs completion)))

(test-case "Ctrl+Up/Down cycles focus by input + bottom-stack order"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define d1 (win 'd1 "d1" 3))
  (define d2 (win 'd2 "d2" 3))
  (define d3 (win 'd3 "d3" 3))
  ;; stack order top-to-bottom: layer(d3) then layer(d1 | d2)
  ;; => focus order: input -> d3 -> d1 -> d2 -> input
  (define st1
    (ui-state-add-bottom-window
     (ui-state-add-bottom-window st0 d1 #:position 'top)
     d3 #:position 'top))
  (define st2 (ui-state-split-window st1 'd1 d2 #:side 'right #:weight 1))
  (define ctrl (tui:mods #t #f #f))
  (define-values (st3 _c3 _e3) (ui-handle-key st2 ctx 'down ctrl))
  (check-equal? (ui-state-focus-id st3) 'd3)
  (define-values (st4 _c4 _e4) (ui-handle-key st3 ctx 'down ctrl))
  (check-equal? (ui-state-focus-id st4) 'd1)
  (define-values (st5 _c5 _e5) (ui-handle-key st4 ctx 'down ctrl))
  (check-equal? (ui-state-focus-id st5) 'd2)
  (define-values (st6 _c6 _e6) (ui-handle-key st5 ctx 'down ctrl))
  (check-equal? (ui-state-focus-id st6) 'input)
  ;; Ctrl+Up goes backwards through the same order
  (define-values (st7 _c7 _e7) (ui-handle-key st6 ctx 'up ctrl))
  (check-equal? (ui-state-focus-id st7) 'd2)
  (define-values (st8 _c8 _e8) (ui-handle-key st7 ctx 'up ctrl))
  (check-equal? (ui-state-focus-id st8) 'd1)
  (define-values (st9 _c9 _e9) (ui-handle-key st8 ctx 'up ctrl))
  (check-equal? (ui-state-focus-id st9) 'd3)
  (define-values (st10 _c10 _e10) (ui-handle-key st9 ctx 'up ctrl))
  (check-equal? (ui-state-focus-id st10) 'input))
