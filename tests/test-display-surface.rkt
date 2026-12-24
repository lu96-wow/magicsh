#lang racket

;;; Tests for pure rendering primitives, display-profile resolution, default
;;; renderer, and the screen-present host boundary.

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/ui/render/styled.rkt"
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/render/viewport.rkt"
         "../magicsh/ui/render/op.rkt"
         "../magicsh/ui/render/frame.rkt"
         "../magicsh/ui/core/workspace.rkt"
         "../magicsh/ui/render/prompt.rkt"
         "../magicsh/ui/render/theme.rkt"
         "../magicsh/ui/core/input-mode.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/profile/profile-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/output/host.rkt"
         "../magicsh/output/sink.rkt"
         "../magicsh/editor/command.rkt"
         "../magicsh/editor/keymap.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))

(test-case "pure rendering primitives and ANSI sink"
  (define sl (styled-line-append (styled-line-from-string "ab")
                                 (styled-line-from-string "cd")))
  (check-equal? (styled-line->string sl) "abcd")
  (define bytes (ops->bytes (list (op-styled-text "hi" (make-face #:fg 'red))
                                  (op-newline))))
  (check-true (regexp-match? #rx"\033\\[" (bytes->string/utf-8 bytes)))
  (define screen (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (screen-row-text screen 0) "ok")
  (define same (make-screen 4 1 (list (list (make-run 0 "ok" #f))) '() '()))
  (check-equal? (render-frame-ops screen same 0 0) '())
  (define changed (make-screen 4 1 (list (list (make-run 0 "hi" #f))) '() '()))
  (check-true (pair? (render-frame-ops screen changed 0 0)))
  (define vp (make-viewport (vector (styled-line-from-string "abcdef")) 0 0 0 3 2 'wrap))
  (check-equal? (vector-length (viewport-vrows vp)) 2))

(test-case "theme/prompt/mode token resolution is pure"
  (define profile
    (display-profile-overlay
     default-display-profile
     (display-profile (hash 'accent (make-face #:fg 'green)
                            'prompt (make-face #:fg 'blue #:attrs '(bold)))
                      (hash)
                      (hash)
                      (hash)
                      (hash) (hash))))
  (check-true (face? (resolve-theme-face profile 'accent)))
  (check-equal? (face-fg (resolve-theme-face profile 'accent)) 'green)
  (check-equal? (face-fg (resolve-theme-face profile 'prompt)) 'blue)
  ;; `default token resolves to the default-theme face for that role
  (check-true (face? (resolve-theme-face default-display-profile 'accent)))
  (define ansi (prompt-output->styled-line "\u001b[31mX\u001b[0m "))
  (check-equal? (styled-line-text ansi) "X ")
  (check-true (vector? (styled-line-faces ansi)))
  (check-equal? (face-fg (styled-line-face ansi 0)) 'red)
  (check-equal? (input-mode-name (resolve-input-mode default-display-profile 'shell))
                'shell)
  (check-equal? (input-mode-submit-policy
                 (resolve-input-mode default-display-profile 'repl))
                'balanced))

(test-case "display-profile keymap overlay merges layers with default UI keys"
  (define base
    (display-profile-overlay
     default-display-profile
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F1" (make-command 'help (λ () (void)))))))
                      (hash) (hash) (hash))))
  (define over
    (display-profile-overlay
     base
     (display-profile (hash) (hash)
                      (hash 'global (compile-keymap
                                     (list (binding "F2" (make-command 'other (λ () (void)))))))
                      (hash) (hash) (hash))))
  (define km (profile->keymap over))
  (define (lookup spec)
    (define-values (k m) (parse-key-spec spec))
    (define c (keymap-lookup km k m '(shell editor global)))
    (and c (command-name c)))
  (check-equal? (lookup "F1") 'help)
  (check-equal? (lookup "F2") 'other)
  (check-equal? (lookup "enter") 'submit)
  (check-equal? (lookup "C-l") 'clear-notices))

(test-case "default UI render/update/resize"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 8 #:cols 40 #:cwd "/work"))
  (define scr (ui-render st0 ctx))
  (check-equal? (screen-width scr) 40)
  (check-equal? (screen-height scr) 8)
  (check-equal? (screen-row-text scr 0) "magicsh:/work $ ")
  (define cur (screen-primary-cursor scr))
  (check-true (cursor? cur))
  (check-equal? (cursor-row cur) 0)
  (check-equal? (cursor-column cur) (string-length "magicsh:/work $ "))

  (define-values (st1 _ctx1 _e1)
    (ui-handle-key st0 ctx #\a no-mods))
  (check-equal? (screen-row-text (ui-render st1 ctx) 0) "magicsh:/work $ a")
  (define-values (st2 _ctx2 _e2)
    (ui-handle-key st1 ctx 'backspace no-mods))
  (check-equal? (input-view-text (ui-state-input st2)) "")

  (define st3 (ui-resize st0 10 50))
  (define scr3 (ui-render st3 ctx))
  (check-equal? (screen-width scr3) 50)
  (check-equal? (screen-height scr3) 10))

(test-case "display host presents screen diff via sink"
  (define port (open-output-string))
  (define host (default-display-host port))
  (define old (make-screen 4 1 (list '()) '() '()))
  (define new (make-screen 4 1 (list (list (make-run 0 "abc" #f))) '() '()))
  (present-screen! host old new 0 0)
  (check-true (regexp-match? #rx"abc" (get-output-string port))))

(define (ops-on-row ops target-row)
  (let loop ([os ops] [row #f] [acc '()])
    (cond
      [(null? os) (reverse acc)]
      [else
       (define o (car os))
       (define row* (if (eq? (op-kind o) 'move)
                        (car (op-args o))
                        row))
       (loop (cdr os) row*
             (if (equal? row* target-row) (cons o acc) acc))])))

(test-case "resize presentation clears stale old UI rows and preserves gaps"
  (define old
    (make-screen 12 6
                 (list (list (make-run 0 "$ " #f))
                       '() '() '()
                       (list (make-run 0 "old-doc" #f))
                       '())
                 '() '()))
  (define new
    (make-screen 12 8
                 (list (list (make-run 0 "$ " #f))
                       '() '() '() '() '()
                       (list (make-run 0 "new-doc" #f))
                       '())
                 '() '()))
  (define ops (render-resize-ops old new 0 0))
  ;; old doc row 4 is now blank -> cleared to EOL without full-width space cells
  (define row4 (ops-on-row ops 4))
  (check-true (ormap (λ (o) (eq? (op-kind o) 'clear-eol)) row4))
  ;; new doc row 6 is painted
  (define row6 (ops-on-row ops 6))
  (check-true (ormap (λ (o) (and (eq? (op-kind o) 'text)
                                 (string-contains? (car (op-args o))
                                                   "new-doc")))
                     row6))
  ;; rows empty in both old and new screens are not touched
  (check-equal? (ops-on-row ops 1) '())
  (check-equal? (ops-on-row ops 5) '()))

(test-case "enlarging terminal preserves empty history rows"
  (define old
    (make-screen 10 4
                 (list (list (make-run 0 "$ " #f))
                       '() '() '())
                 '() '()))
  (define new
    (make-screen 12 8
                 (list (list (make-run 0 "$ " #f))
                       '() '() '() '() '()
                       (list (make-run 0 "doc" #f))
                       '())
                 '() '()))
  ;; Rows empty in both models may hold real terminal scrollback/history after
  ;; enlargement; they must be left untouched, including newly exposed rows.
  (define ops (render-resize-ops old new 0 0))
  (check-equal? (ops-on-row ops 1) '())
  (check-equal? (ops-on-row ops 4) '())
  ;; The new doc row is still painted.
  (define row6 (ops-on-row ops 6))
  (check-true (ormap (λ (o) (and (eq? (op-kind o) 'text)
                                 (string-contains? (car (op-args o)) "doc")))
                     row6))
  ;; Explicit extra-clear-rows remains available for rows known to be owned.
  (define ops-clear (render-resize-ops old new 0 0 #:extra-clear-rows '(1 2)))
  (check-true (ormap (λ (o) (eq? (op-kind o) 'clear-eol))
                     (ops-on-row ops-clear 1))))

(test-case "widening terminal does not clear untouched history rows"
  (define old
    (make-screen 10 4
                 (list (list (make-run 0 "$ " #f))
                       '() '() '())
                 '() '()))
  (define new
    (make-screen 14 4
                 (list (list (make-run 0 "$ " #f))
                       '() '() '())
                 '() '()))
  (define ops (render-resize-ops old new 0 0))
  ;; Row 1 was empty in both models: reflowed history in its newly exposed
  ;; right strip must not be erased.
  (check-equal? (ops-on-row ops 1) '()))

(test-case "resize remap shifts old UI rows and preserves exposed history"
  (define old
    (make-screen 10 4
                 (list '()
                       (list (make-run 0 "$ " #f))
                       '() '())
                 (list (cursor 1 2 #t))
                 '()))
  ;; Terminal grows by 2 rows, keeping bottom anchored: old UI moves down 2.
  (define new
    (make-screen 10 6
                 (list '() '() '()
                       (list (make-run 0 "$ " #f))
                       '()
                       (list (make-run 0 "dock" #f)))
                 (list (cursor 3 2 #t))
                 '()))
  (define remapped (screen-remap-resize old 10 6 2))
  (define ops (render-frame-ops remapped new 0 0))
  ;; Newly exposed history rows 0..2 are untouched; prompt moved with terminal
  ;; needs no rewrite; only the new dock row is painted.
  (check-equal? (ops-on-row ops 0) '())
  (check-equal? (ops-on-row ops 1) '())
  (check-equal? (ops-on-row ops 2) '())
  ;; Row 3 only receives the final cursor move; its prompt text is unchanged.
  (check-false (ormap (λ (o) (memq (op-kind o) '(text styled-text clear-eol)))
                      (ops-on-row ops 3)))
  (check-true (ormap (λ (o) (and (eq? (op-kind o) 'text)
                                 (string-contains? (car (op-args o)) "dock")))
                     (ops-on-row ops 5))))

(test-case "resize presentation host writes clears for vacated rows"
  (define port (open-output-string))
  (define host (default-display-host port))
  (define old (make-screen 8 3
                           (list (list (make-run 0 "$ " #f))
                                 (list (make-run 0 "doc" #f))
                                 '())
                           '() '()))
  (define new (make-screen 8 5
                           (list (list (make-run 0 "$ " #f))
                                 '() '() '()
                                 (list (make-run 0 "doc2" #f)))
                           '() '()))
  (present-resize! host old new 0 0)
  (define out (get-output-string port))
  ;; row 2 (1-based) vacated doc row is rewritten as blanks, row 5 has doc2
  (check-true (string-contains? out "\u001b[2;1H"))
  (check-true (string-contains? out "doc2")))

(test-case "clear rows/screen ops clear whole lines and move cursor"
  (define ops (clear-rows-ops '(3 1 3) 2 4))
  (check-equal? (map op-kind ops)
                '(move clear-line move clear-line cursor-show move))
  (check-equal? (op-args (list-ref ops 0)) (list 1 0))
  (check-equal? (op-args (list-ref ops 2)) (list 3 0))
  (check-equal? (op-args (list-ref ops 5)) (list 2 4))
  (define bytes (bytes->string/utf-8 (ops->bytes ops)))
  (check-true (string-contains? bytes "\u001b[2K"))
  (define old (make-screen 8 5
                           (list (list (make-run 0 "a" #f))
                                 '()
                                 (list (make-run 0 "b" #f))
                                 '() '())
                           '() '()))
  (define clear-ops (clear-screen-ops old 1 2))
  ;; only rows 0 and 2 were owned by the old screen
  (check-equal? (map op-args
                     (filter (λ (o) (eq? (op-kind o) 'move)) clear-ops))
                (list (list 0 0) (list 2 0) (list 1 2))))
