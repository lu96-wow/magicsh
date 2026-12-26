#lang racket

;;; Tests for the pure input-view coordinate API and the default UI
;;; controller/submit behavior over injected capabilities.

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/render/styled.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/profile/profile-view.rkt"
         "../magicsh/editor/model.rkt"
         "../magicsh/editor/indent.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/computation.rkt"
         "../magicsh/exec/env-ops.rkt"
         "../magicsh/repl/value.rkt"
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

(test-case "input-view exposes virtual screen size and physical cursor line coords"
  (define iv (make-input-view #:rows 10 #:cols 40 #:reserve 2
                              #:anchor-row 4 #:anchor-col 0))
  (define-values (rows cols) (input-view-terminal-size iv))
  (check-equal? rows 10)
  (check-equal? cols 40)
  (define-values (avail-cols avail-rows) (input-view-available-size iv))
  (check-equal? avail-cols 40)
  (check-equal? avail-rows 8)
  (define win (input-view-window-rect iv))
  (check-equal? (rect-x win) 0)
  (check-equal? (rect-y win) 0)
  (check-equal? (rect-w win) 40)
  (check-equal? (rect-h win) 8)

  (define iv2 (input-view-set-text iv "abcd\nef"))
  (define layout (layout-input iv2))
  (check-equal? (input-layout-total-rows layout) 2)
  (check-equal? (input-layout-drop layout) 0)
  (check-equal? (input-layout-visible-height layout) 2)
  (define line0 (input-line-terminal-origin iv2 0 layout))
  (check-true (terminal-point? line0))
  (check-equal? (terminal-point-row line0) 4)
  (check-equal? (terminal-point-col line0) 0)
  (define line1 (input-line-terminal-origin iv2 1 layout))
  (check-equal? (terminal-point-row line1) 5)
  (check-equal? (terminal-point-col line1) 0)
  (define tp (input-cursor-terminal-pos iv2 layout))
  (check-equal? (terminal-point-row tp) 5)
  (check-equal? (terminal-point-col tp) 4)
  (define sp (input-cursor-screen-pos iv2 layout))
  (check-equal? (screen-point-row sp) 5)
  (check-equal? (screen-point-col sp) 4)
  (check-equal? (input-terminal-pos->screen-pos iv2 tp) sp)
  (check-equal? (input-screen-pos->terminal-pos iv2 sp) tp)
  (define doc-tp (input-doc-pos->terminal-pos iv2 (make-point 1 2) layout))
  (check-equal? (terminal-point-row doc-tp) 5)
  (check-equal? (terminal-point-col doc-tp) 4))

(test-case "input-view viewport scroll keeps cursor visible and hides top lines"
  (define iv (make-input-view #:rows 5 #:cols 20 #:reserve 0
                              #:anchor-row 0 #:anchor-col 0))
  (define iv2 (input-view-set-text iv "0\n1\n2\n3\n4\n5\n6"))
  (define layout (layout-input iv2))
  (check-equal? (input-layout-total-rows layout) 7)
  (check-equal? (input-layout-drop layout) 2)
  (check-equal? (input-layout-visible-height layout) 5)
  (check-equal? (input-layout-top-row layout) 0)
  (check-false (input-line-visible? iv2 0 layout))
  (check-false (input-line-visible? iv2 1 layout))
  (check-true (input-line-visible? iv2 2 layout))
  (check-equal? (terminal-point-row (input-line-terminal-origin iv2 2 layout)) 0)
  (check-equal? (terminal-point-row (input-line-terminal-origin iv2 6 layout)) 4)
  (define tp (input-cursor-terminal-pos iv2 layout))
  (check-equal? (terminal-point-row tp) 4)
  (check-equal? (terminal-point-col tp) 3))

(test-case "input-view prompt + wrap maps cursor to next visual row"
  (define iv (make-input-view #:rows 6 #:cols 10 #:reserve 0
                              #:anchor-row 1 #:anchor-col 0))
  (define iv2 (input-view-set-text iv "12345678"))
  (define layout (layout-input iv2))
  (check-equal? (input-layout-width layout) 10)
  (check-equal? (input-layout-total-rows layout) 2)
  (define vp (input-cursor-visual-pos iv2 layout))
  (check-equal? (visual-point-row vp) 1)
  (check-equal? (visual-point-col vp) 0)
  (define tp (input-cursor-terminal-pos iv2 layout))
  (check-equal? (terminal-point-row tp) 2)
  (check-equal? (terminal-point-col tp) 0))

(test-case "input-view face override reaches every syntax layer"
  (define comment-face (make-face #:fg 'magenta))
  (define iv (make-input-view
              #:rows 5 #:cols 40
              #:face-override (λ (r)
                                (and (eq? r 'syntax-comment) comment-face))))
  (define lines (input-styled-lines (input-view-set-text iv "# hi")))
  (define line0 (vector-ref lines 0))
  (check-true (styled-line? line0))
  (check-equal? (styled-line-face line0 2) comment-face)
  (check-equal? (styled-line-face line0 3) comment-face))

(test-case "default UI edits input and renders prompt/cursor"
  (define-values (st0 ctx _log) (make-test-ui default-display-profile
                                              #:rows 12 #:cols 60
                                              #:anchor-row 3 #:anchor-col 0))
  (define st1 (type-text st0 ctx "echo hi"))
  (check-equal? (input-view-text (ui-state-input st1)) "echo hi")
  (define prompt "magicsh:/work $ ")
  (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st1)))
                prompt)
  (define layout (layout-input (ui-state-input st1)))
  (check-equal? (terminal-point-row (input-layout-cursor-terminal layout)) 3)
  (check-equal? (terminal-point-col (input-layout-cursor-terminal layout))
                (+ (string-length prompt) 7))
  (define scr (ui-render st1 ctx))
  (check-equal? (screen-width scr) 60)
  (check-equal? (screen-height scr) 12)
  (define cur (screen-primary-cursor scr))
  (check-true (cursor? cur))
  (check-equal? (cursor-row cur) 3)
  (check-equal? (cursor-column cur) (+ (string-length prompt) 7))
  ;; pure state remains immutable
  (check-equal? (input-view-text (ui-state-input st0)) ""))

(test-case "submit runs capabilities, commits input, reclaims cursor and resets"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile
                  #:rows 12 #:cols 60 #:anchor-row 3
                  #:cursor-results (list (list #t 8 0) (list #t 9 0))))
  (define st1 (type-text st0 ctx "echo hi"))
  (define-values (st2 ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (check-not-false (memq 'commit-line (log-items log)))
  (check-not-false (member (list 'run-source "echo hi") (log-items log)))
  (check-equal? (input-view-text (ui-state-input st2)) "")
  (check-equal? (input-view-anchor-row (ui-state-input st2)) 8)
  (check-false (ui-state-running? st2))
  (check-equal? (input-view-prompt-line (ui-state-input st2))
                (input-view-prompt-line (ui-state-input st0))))

(test-case "cursor not at column 0 forces another newline and requery"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile
                  #:cursor-results (list (list #t 8 5) (list #t 9 0))))
  (define st1 (type-text st0 ctx "echo hi"))
  (define-values (st2 _ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (define commits
    (for/list ([x (in-list (log-items log))] #:when (eq? x 'commit-line)) x))
  ;; one commit for input submission + one for cursor col>0
  (check-equal? (length commits) 2)
  (check-equal? (input-view-anchor-row (ui-state-input st2)) 9)
  (check-equal? (input-view-anchor-col (ui-state-input st2)) 0))

(test-case "empty submit commits a blank line and queries cursor"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile
                  #:cursor-results (list (list #t 4 0))))
  (define-values (st1 ctx1 exit1) (ui-submit st0 ctx))
  (check-false exit1)
  (check-equal? (input-view-text (ui-state-input st1)) "")
  (check-equal? (input-view-anchor-row (ui-state-input st1)) 4)
  (check-not-false (memq 'commit-line (log-items log)))
  (check-equal? (ui-context-session ctx1) (ui-context-session ctx)))

(test-case "explicit shell exit returns exit code"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:run-source (λ (sess _src) (values sess 7 7))))
  (define st1 (type-text st0 ctx "exit 7"))
  (define-values (_st2 _ctx2 exit2) (ui-submit st1 ctx))
  (check-equal? exit2 7))

(test-case "shell incomplete input inserts continuation newline"
  (define-values (st0 ctx log) (make-test-ui default-display-profile))
  (define-values (st1 _ctx-p _e-p) (ui-handle-paste st0 ctx "echo \"abc"))
  (define-values (st2 _ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (check-false (ormap (λ (x) (and (pair? x) (eq? (car x) 'run-source)))
                      (log-items log)))
  (check-true (string-contains? (input-view-text (ui-state-input st2)) "\n")))

(test-case "repl auto mode submits balanced expression through run-repl"
  (define-values (st0 ctx log) (make-test-ui default-display-profile))
  (define st1 (type-text st0 ctx "(+ 1 2)"))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (check-false (input-view-locked? (ui-state-input st1)))
  (define-values (st2 _ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (check-not-false (member (list 'run-repl "(+ 1 2)") (log-items log)))
  (check-not-false (member (list 'print-values '(42)) (log-items log)))
  (check-equal? (input-view-text (ui-state-input st2)) "")
  (check-equal? (input-view-mode (ui-state-input st2)) 'shell))

(test-case "top-level repl output suppresses internal values but keeps results"
  (define e (env-set-exported-var (env-empty) "TOP" "secret"))
  (define snap (config-env-snapshot (env-config e)))
  (define comp (sh-comp (λ (ctx) (values ctx 0)) "echo hi"))
  (define def (sh-def-value 'temp-def #f void))
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile
                  #:run-repl (λ (sess _src)
                               (values sess 0
                                       (list e
                                             (env-config e)
                                             snap
                                             comp
                                             def
                                             (void)
                                             (list 'ok 1))
                                       #f))))
  (define st1 (type-text st0 ctx "(load-env \"x\")"))
  (define-values (_st2 _ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (check-not-false (member (list 'print-values '((ok 1))) (log-items log)))
  (check-false
   (ormap (λ (x)
            (and (pair? x)
                 (eq? (car x) 'print-values)
                 (ormap (λ (v)
                          (or (env? v)
                              (config-env? v)
                              (config-snapshot? v)
                              (sh-comp? v)
                              (sh-def-value? v)))
                        (cadr x))))
          (log-items log))))

(test-case "C-t toggles locked repl mode and prompt"
  (define-values (st0 ctx _log) (make-test-ui default-display-profile))
  (define-values (st1 _ctx1 exit1) (press st0 ctx #\t ctrl-mods))
  (check-false exit1)
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (check-true (input-view-locked? (ui-state-input st1)))
  (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st1)))
                "magicsh(repl)> "))

(test-case "newline indentation aligns previous line first char, no fixed +2"
  (check-equal? (indent-for-newline "(foo" 0 4 'repl) "")
  (check-equal? (indent-for-newline "  (foo" 0 6 'repl) "  ")
  (check-equal? (indent-for-newline "echo \"abc" 0 9 'shell) "")
  (check-equal? (indent-for-newline "  echo \"abc" 0 11 'shell) "  "))

(test-case "growing input view upward emits scroll-up capability"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile
                  #:rows 8 #:cols 40 #:anchor-row 6))
  (define-values (st1 _ctx-p _e-p) (ui-handle-paste st0 ctx "echo \"a"))
  (define-values (st2 ctx2 _e2) (ui-submit st1 ctx))
  (check-equal? (input-view-text (ui-state-input st2)) "echo \"a\n")
  (define st3 (type-text st2 ctx2 "b"))
  (define-values (st4 _ctx4 _e4) (ui-submit st3 ctx2))
  (check-true (ormap (λ (x)
                       (and (pair? x) (eq? (car x) 'scroll-up)))
                     (log-items log))))

(test-case "default UI theme does not mask scanner word/syntax colors in repl mode"
  (define-values (st0 ctx _log) (make-test-ui default-display-profile
                                              #:rows 8 #:cols 50))
  (define st1 (type-text st0 ctx "(hello world)"))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (define iv (ui-state-input st1))
  (define lines (input-styled-lines iv))
  (define line0 (vector-ref lines 0))
  (define prompt-w (prompt-display-width (input-view-prompt-line iv)))
  ;; '(' at 0 gets a bracket face; 'hello' starts at 1 and must keep word color.
  (define h-face (styled-line-face line0 (+ prompt-w 1)))
  (check-true (face? h-face))
  (check-not-false (face-fg h-face)))

(test-case "typed brackets and quotes auto-pair, skip over close and delete pairs"
  (define-values (st0 ctx _log) (make-test-ui default-display-profile))
  ;; Opening bracket inserts its partner and keeps the caret between them.
  (define st1 (type-text st0 ctx "("))
  (check-equal? (input-view-text (ui-state-input st1)) "()")
  (check-equal? (input-view-cursor-point (ui-state-input st1)) (make-point 0 1))
  ;; Typing the closing bracket skips over the auto-inserted partner.
  (define st2 (type-text st1 ctx ")"))
  (check-equal? (input-view-text (ui-state-input st2)) "()")
  (check-equal? (input-view-cursor-point (ui-state-input st2)) (make-point 0 2))
  ;; Backspace between an empty pair deletes both characters.
  (define-values (st4 _c4 _e4) (ui-handle-key st1 ctx 'backspace no-mods))
  (check-equal? (input-view-text (ui-state-input st4)) "")
  ;; Delete on an empty pair deletes both characters.
  (define-values (st5 _c5 _e5) (ui-handle-key st2 ctx 'home no-mods))
  (define values-del (call-with-values (λ () (ui-handle-key st5 ctx 'del no-mods)) list))
  (check-equal? (input-view-text (ui-state-input (car values-del))) "")

  ;; Next close already owned by an enclosing opener -> insert a fresh pair.
  (define-values (st6 _c6 _e6) (ui-handle-key st1 ctx #\( no-mods))
  (check-equal? (input-view-text (ui-state-input st6)) "(())")
  (check-equal? (input-view-cursor-point (ui-state-input st6)) (make-point 0 2))

  ;; Orphan close on the right is reused instead of duplicating it.
  (define-values (st7 _c7 _e7) (ui-handle-paste st0 ctx ")"))
  (define-values (st8 _c8 _e8) (ui-handle-key st7 ctx 'home no-mods))
  (define st9 (type-text st8 ctx "("))
  (check-equal? (input-view-text (ui-state-input st9)) "()")
  (check-equal? (input-view-cursor-point (ui-state-input st9)) (make-point 0 1))

  ;; Quotes auto-pair in shell mode; single quotes pair there but not in repl.
  (define st10 (type-text st0 ctx "\""))
  (check-equal? (input-view-text (ui-state-input st10)) "\"\"")
  (check-equal? (input-view-cursor-point (ui-state-input st10)) (make-point 0 1))
  (define st11 (type-text st0 ctx "'"))
  (check-equal? (input-view-text (ui-state-input st11)) "''")
  (define-values (st12 _c12 _e12) (press st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st12)) 'repl)
  (define st13 (type-text st12 ctx "\""))
  (check-equal? (input-view-text (ui-state-input st13)) "\"\"")
  (define st14 (type-text st12 ctx "'"))
  (check-equal? (input-view-text (ui-state-input st14)) "'"))

(test-case "backspace at line start deletes only the newline, not a close char"
  ;; Previous line ends with '(' and the next line is '))'.  The ')' at
  ;; column 0 must not be treated as the partner of the previous line's '('.
  (define-values (st0 ctx _log) (make-test-ui default-display-profile))
  (define-values (st1 _c1 _e1) (ui-handle-paste st0 ctx "(\n))"))
  (define-values (st2 _c2 _e2) (ui-handle-key st1 ctx 'home no-mods))
  (check-equal? (input-view-cursor-point (ui-state-input st2)) (make-point 1 0))
  (define-values (st3 _c3 _e3) (ui-handle-key st2 ctx 'backspace no-mods))
  (check-equal? (input-view-text (ui-state-input st3)) "())")
  (check-equal? (input-view-cursor-point (ui-state-input st3)) (make-point 0 1)))

(test-case "input-view-line-text reads document lines directly"
  (define iv (input-view-set-text (make-input-view) "one\ntwo\n"))
  (check-equal? (input-view-line-text iv 0) "one")
  (check-equal? (input-view-line-text iv 1) "two")
  (check-equal? (input-view-line-text iv 2) "")
  (check-equal? (input-view-line-text iv 9) "")
  (check-equal? (input-view-line-text iv -1) ""))
