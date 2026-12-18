#lang racket

;;; Unit tests for s-exp input mode: scanner, bracket roles/pairs, cursor match,
;;; theme faces, and Enter/submit decisions in the pure REPL state machine.

(require rackunit
         racket/list
         (only-in tui key-event no-mods mods)
         "../../magicsh/editor/sexp-scan.rkt"
         "../../magicsh/ui/sexp-theme.rkt"
         "../../magicsh/ui/styled.rkt"
         "../../magicsh/repl/state.rkt"
         "../../magicsh/repl/effects.rkt"
         "../../magicsh/ui/buoy/state.rkt"
         "../../magicsh/ui/buoy/view.rkt"
         "../../magicsh/ui/buoy/plans.rkt"
         "../../magicsh/ui/buoy/event.rkt"
         "../../magicsh/editor/model.rkt"
         "../../magicsh/editor/command.rkt"
         "../../magicsh/editor/state.rkt"
         "../../magicsh/editor/edit.rkt"
         "../../magicsh/editor/commands.rkt"
         "../../magicsh/editor/dispatch.rkt"
         "../../magicsh/ui/op.rkt")

(define (role str line col)
  (sexp-role-at (scan-sexp-text str) line col))

(define (pair str line col)
  (sexp-pair-at (scan-sexp-text str) line col))

(define (run-repl-events st events)
  (for/fold ([st st] [fxs '()])
            ([ev (in-list events)])
    (define-values (st* fx) (repl-handle-event st ev))
    (values st* (append fxs fx))))

(define (type-text st s)
  (for/fold ([st st]) ([ch (in-string s)])
    (define-values (st* _fx)
      (repl-handle-event st (key-event ch no-mods)))
    st*))

(define ctrl-mods (mods #t #f #f))

(define (to-mode st mode)
  (if (eq? (buoy-input-mode (repl-state-buoy st)) mode)
      st
      (let-values ([(st* _fx) (repl-handle-event st (key-event #\t ctrl-mods))])
        st*)))

(define (effects-of fxs pred)
  (for/list ([fx (in-list fxs)] #:when (pred fx)) fx))

(test-case "auto '(' mode is edit-driven and unlocked"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (check-equal? (buoy-input-mode (repl-state-buoy st0)) 'shell)
  (check-false (buoy-input-mode-locked? (repl-state-buoy st0)))
  ;; bare identifier stays shell until Ctrl+T
  (define st-a (type-text st0 "a"))
  (check-equal? (buoy-input-mode (repl-state-buoy st-a)) 'shell)
  (check-equal? (buoy-prompt (repl-state-buoy st-a)) "$ ")
  ;; first non-whitespace '(' auto-promotes (unlocked)
  (define st1 (type-text st0 "("))
  (check-equal? (buoy-input-mode (repl-state-buoy st1)) 'sexp)
  (check-false (buoy-input-mode-locked? (repl-state-buoy st1)))
  (check-equal? (buoy-prompt (repl-state-buoy st1)) "magicsh(sexp)> ")
  ;; deleting the leading '(' auto-reverts to shell
  (define-values (st1b _fx1b)
    (repl-handle-event st1 (key-event 'backspace no-mods)))
  (check-equal? (buoy-input-mode (repl-state-buoy st1b)) 'shell)
  (check-equal? (buoy-prompt (repl-state-buoy st1b)) "$ ")
  ;; whitespace before '(' still auto-promotes
  (define st2 (type-text st0 "  ("))
  (check-equal? (buoy-input-mode (repl-state-buoy st2)) 'sexp)
  ;; '(' after other text does not auto-promote
  (define st3 (type-text st0 "echo ("))
  (check-equal? (buoy-input-mode (repl-state-buoy st3)) 'shell)
  ;; reset/reclaim clears auto mode back to shell
  (define-values (st4 _fx4)
    (repl-handle-event st1 (cursor-result-event #t 0 0)))
  (check-equal? (buoy-input-mode (repl-state-buoy st4)) 'shell)
  (check-equal? (buoy-prompt (repl-state-buoy st4)) "$ "))

(test-case "Ctrl+T locks s-exp mode until toggled again"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define-values (st1 fx1)
    (repl-handle-event st0 (key-event #\t ctrl-mods)))
  (check-equal? (buoy-input-mode (repl-state-buoy st1)) 'sexp)
  (check-true (buoy-input-mode-locked? (repl-state-buoy st1)))
  (check-equal? (buoy-prompt (repl-state-buoy st1)) "magicsh(sexp)> ")
  (check-true (ormap write-ops-effect? fx1))
  ;; bare identifier and editing stay locked in s-exp mode
  (define st2 (type-text st1 "a"))
  (check-equal? (buoy-input-mode (repl-state-buoy st2)) 'sexp)
  (check-true (buoy-input-mode-locked? (repl-state-buoy st2)))
  (define st3 (type-text st1 "(a)"))
  (check-equal? (buoy-input-mode (repl-state-buoy st3)) 'sexp)
  ;; reset keeps locked s-exp mode
  (define-values (st3r _fx3r)
    (repl-handle-event st3 (cursor-result-event #t 0 0)))
  (check-equal? (buoy-input-mode (repl-state-buoy st3r)) 'sexp)
  (check-true (buoy-input-mode-locked? (repl-state-buoy st3r)))
  ;; Ctrl+T -> shell unlocks, and does not immediately bounce back on existing '('
  (define-values (st4 _fx4)
    (repl-handle-event st3 (key-event #\t ctrl-mods)))
  (check-equal? (buoy-input-mode (repl-state-buoy st4)) 'shell)
  (check-false (buoy-input-mode-locked? (repl-state-buoy st4)))
  (check-equal? (buoy-prompt (repl-state-buoy st4)) "$ ")
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st4))) "(a)")
  ;; next text edit re-runs auto derivation; text still starts with '(' -> auto sexp
  (define st5 (type-text st4 ")"))
  (check-equal? (buoy-input-mode (repl-state-buoy st5)) 'sexp)
  (check-false (buoy-input-mode-locked? (repl-state-buoy st5))))

(test-case "strict bracket pairs and depth roles"
  (define s (scan-sexp-text "(a [b] c)\n"))
  (check-true (sexp-scan-complete? s))
  (check-equal? (pair "(a [b] c)\n" 0 0) '(0 . 8))
  (check-equal? (pair "(a [b] c)\n" 0 8) '(0 . 0))
  (check-equal? (pair "(a [b] c)\n" 0 3) '(0 . 5))
  (check-equal? (pair "(a [b] c)\n" 0 5) '(0 . 3))
  (check-equal? (role "(a [b] c)\n" 0 0) 'bracket-depth-0-bracket)
  (check-equal? (role "(a [b] c)\n" 0 1) 'bracket-depth-0)
  (check-equal? (role "(a [b] c)\n" 0 3) 'bracket-depth-1-bracket)
  (check-equal? (role "(a [b] c)\n" 0 4) 'bracket-depth-1)
  (check-equal? (role "(a [b] c)\n" 0 8) 'bracket-depth-0-bracket)
  (check-false (role "(a [b] c)\n" 0 9)))

(test-case "multiline depth and pairing"
  (define src "(a\n (b))")
  (define s (scan-sexp-text src))
  (check-true (sexp-scan-complete? s))
  (check-equal? (role src 0 0) 'bracket-depth-0-bracket)
  (check-equal? (role src 1 1) 'bracket-depth-1-bracket)
  (check-equal? (role src 1 2) 'bracket-depth-1)
  (check-equal? (role src 1 3) 'bracket-depth-1-bracket)
  (check-equal? (role src 1 4) 'bracket-depth-0-bracket)
  (check-equal? (pair src 0 0) '(1 . 4))
  (check-equal? (pair src 1 1) '(1 . 3)))

(test-case "strings comments and char literals hide brackets"
  (define strs "(a \"[\" b)\n")
  (check-true (sexp-scan-complete? (scan-sexp-text strs)))
  (check-false (pair strs 0 4))
  (check-equal? (role strs 0 4) 'bracket-depth-0)
  (check-equal? (pair strs 0 0) '(0 . 8))
  ;; line comment
  (define cmt "(a ; [\nb)\n")
  (check-true (sexp-scan-complete? (scan-sexp-text cmt)))
  (check-equal? (pair cmt 0 0) '(1 . 1))
  (check-false (pair cmt 0 5))
  ;; block comment, nested
  (define blk "(a #| ( [ |# b)\n")
  (check-true (sexp-scan-complete? (scan-sexp-text blk)))
  (check-false (pair blk 0 6))
  (check-equal? (pair blk 0 0) '(0 . 14))
  ;; character literal #\(
  (define chr "(a #\\( b)")
  (check-true (sexp-scan-complete? (scan-sexp-text chr)))
  (check-false (pair chr 0 4))
  (check-equal? (role chr 0 4) 'bracket-depth-0))

(test-case "incomplete and mismatched input"
  (check-false (sexp-scan-complete? (scan-sexp-text "(a")))
  (check-false (sexp-scan-complete? (scan-sexp-text "(a]")))
  (check-false (sexp-scan-complete? (scan-sexp-text ")")))
  (check-false (sexp-scan-complete? (scan-sexp-text "(a \"b")))
  (check-false (sexp-scan-complete? (scan-sexp-text "(a #| b")))
  (check-true (sexp-scan-complete? (scan-sexp-text "(a [b] {c})")))
  (check-true (sexp-scan-complete? (scan-sexp-text "(a\n; ; [\n)"))))

(test-case "cursor match highlighting"
  (define src "(a [b] c)\n")
  (define s (scan-sexp-text src))
  (define (matched cursor)
    (sexp-scan->matched-role-lines s cursor))
  (define m0 (matched (cons 0 0)))
  (check-equal? (vector-ref (vector-ref m0 0) 0) 'bracket-depth-0-match)
  (check-equal? (vector-ref (vector-ref m0 0) 8) 'bracket-depth-0-match)
  (check-equal? (vector-ref (vector-ref m0 0) 3) 'bracket-depth-1-bracket)
  ;; cursor immediately after closing bracket
  (define m-after (matched (cons 0 9)))
  (check-equal? (vector-ref (vector-ref m-after 0) 0) 'bracket-depth-0-match)
  (check-equal? (vector-ref (vector-ref m-after 0) 8) 'bracket-depth-0-match)
  ;; inner bracket
  (define m1 (matched (cons 0 3)))
  (check-equal? (vector-ref (vector-ref m1 0) 3) 'bracket-depth-1-match)
  (check-equal? (vector-ref (vector-ref m1 0) 5) 'bracket-depth-1-match)
  (check-equal? (vector-ref (vector-ref m1 0) 0) 'bracket-depth-0-bracket)
  ;; unmatched close does not match
  (define u (scan-sexp-text ")"))
  (check-equal? (sexp-match-positions u (cons 0 0)) '()))

(test-case "bracket theme faces"
  (define f0 (sexp-role->face 'bracket-depth-0))
  (define fb (sexp-role->face 'bracket-depth-0-bracket)
  )
  (define fm (sexp-role->face 'bracket-depth-0-match))
  (check-true (face? f0))
  (check-true (face? fb))
  (check-true (face? fm))
  (check-true (rgb? (face-bg f0)))
  (check-equal? (face-bg fb) (face-bg f0))
  (check-equal? (face-bg fm) (face-bg f0))
  (check-true (and (memq 'bold (face-attrs fm)) #t))
  (check-false (face? (sexp-role->face #f)))
  (define faces (sexp-scan->face-lines (scan-sexp-text "(a)") (cons 0 0)))
  (check-true (vector? (vector-ref faces 0)))
  (check-true (face? (vector-ref (vector-ref faces 0) 0)))
  (check-equal? (face-fg (vector-ref (vector-ref faces 0) 0))
                (face-fg (sexp-role->face 'bracket-depth-0-match))))

(test-case "syntax roles: comments, strings, numbers, chars and keywords"
  (define src "(define (foo x) ; note\n  (if x \"hi\" 42 #\\a))")
  (define s (scan-sexp-text src))
  (check-true (sexp-scan-complete? s))
  ;; keyword categories
  (check-equal? (sexp-syntax-role-at s 0 1) 'syntax-keyword-def)
  (check-equal? (sexp-syntax-role-at s 1 3) 'syntax-keyword-control)
  ;; line comment
  (check-equal? (sexp-syntax-role-at s 0 16) 'syntax-comment)
  (check-equal? (sexp-syntax-role-at s 0 19) 'syntax-comment)
  ;; string / number / character literal
  (check-equal? (sexp-syntax-role-at s 1 9) 'syntax-string)
  (check-equal? (sexp-syntax-role-at s 1 14) 'syntax-number)
  (check-equal? (sexp-syntax-role-at s 1 18) 'syntax-string)
  ;; ordinary identifier has no syntax role but gets stable word color
  (define wr (sexp-word-role-at s 0 10))
  (check-true (and wr (symbol? wr)))
  (check-equal? (sexp-word-role-at s 0 11) wr)
  ;; same word on another line maps to same role; different word differs
  (check-equal? (sexp-word-role-at (scan-sexp-text "(foo\n foo)") 1 1)
                (sexp-word-role-at (scan-sexp-text "(foo\n foo)") 0 1))
  ;; block comments and strings stay hidden from brackets but are colored
  (define blk "(a #| [ |# \"[\")")
  (define sb (scan-sexp-text blk))
  (check-true (sexp-scan-complete? sb))
  (check-equal? (sexp-syntax-role-at sb 0 3) 'syntax-comment)
  (check-equal? (sexp-syntax-role-at sb 0 4) 'syntax-comment)
  (check-equal? (sexp-syntax-role-at sb 0 11) 'syntax-string)
  (check-false (sexp-pair-at sb 0 4)))

(test-case "layered faces compose bracket background + word + syntax foreground"
  (define src "(define (foo x) ; note\n  (if x \"hi\" 42))")
  (define s (scan-sexp-text src))
  (define faces (sexp-scan->face-lines s (cons 1 2)))
  (define kw (vector-ref (vector-ref faces 0) 2))
  (check-true (face? kw))
  (check-equal? (face-fg kw) (face-fg (sexp-role->face 'syntax-keyword-def)))
  (check-true (rgb? (face-bg kw)))
  (define cmt (vector-ref (vector-ref faces 0) 16))
  (check-true (and (memq 'italic (face-attrs cmt)) #t))
  (check-true (rgb? (face-bg cmt))))

(test-case "cursor word color is suppressed at the caret"
  (define src "(foo foo)")
  (define s (scan-sexp-text src))
  (define faces (sexp-scan->face-lines s (cons 0 1)))
  (define line0 (vector-ref faces 0))
  ;; caret word foo (col 1..4) loses word-color (only bracket bg remains);
  ;; the other foo keeps its word-color foreground.
  (check-false (face-fg (vector-ref line0 1)))
  (check-true (face? (vector-ref line0 1)))
  (check-true (face? (vector-ref line0 5)))
  (check-true (rgb? (face-fg (vector-ref line0 5))))
  (check-true (rgb? (face-bg (vector-ref line0 5)))))

(test-case "cursor at document end helper"
  (check-true (cursor-at-document-end? "(a)" (cons 0 3)))
  (check-false (cursor-at-document-end? "(a)" (cons 0 2)))
  (check-true (cursor-at-document-end? "(a)\n(b)" (cons 1 3)))
  (check-false (cursor-at-document-end? "(a)\n(b)" (cons 0 3))))

(test-case "Enter submits s-exp only when balanced and cursor at end"
  (define st0 (to-mode (make-repl-state 24 80 0 0 #:prompt "$ ") 'sexp))
  (check-equal? (buoy-prompt (repl-state-buoy st0)) "magicsh(sexp)> ")
  (define st1 (type-text st0 "(+ 1 2)"))
  (define-values (st2 fx2)
    (repl-handle-event st1 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st2) 'running)
  (check-equal? (length (effects-of fx2 run-sexp-effect?)) 1)
  (check-equal? (run-sexp-effect-source
                 (car (effects-of fx2 run-sexp-effect?)))
                "(+ 1 2)")

  ;; incomplete: Enter inserts newline and stays editing
  (define st3 (type-text st0 "(+ 1"))
  (define-values (st4 fx4)
    (repl-handle-event st3 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st4) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st4))) "(+ 1\n  ")
  (check-false (pair? (effects-of fx4 run-sexp-effect?)))
  (check-equal? (buoy-prompt (repl-state-buoy st4)) "magicsh(sexp)> ")

  ;; multiline indentation: Enter copies the current line's leading whitespace
  (define st3i
    (type-text (to-mode (make-repl-state 24 80 0 0 #:prompt "$ ") 'sexp)
               "  (+ 1"))
  (define-values (st4i _fx4i)
    (repl-handle-event st3i (key-event 'enter no-mods)))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st4i)))
                "  (+ 1\n    ")

  ;; balanced but cursor in middle: Enter edits (newline), does not submit
  (define st5 (type-text st0 "(a b)"))
  (define-values (st6 fx6)
    (run-repl-events st5 (list (key-event 'left no-mods)
                               (key-event 'left no-mods)
                               (key-event 'enter no-mods))))
  (check-equal? (repl-state-mode st6) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st6))) "(a \n  b)")
  (check-false (pair? (effects-of fx6 run-sexp-effect?)))

  ;; locked s-exp mode ignores deleting leading '('
  (define st7 (type-text st0 "("))
  (check-equal? (buoy-prompt (repl-state-buoy st7)) "magicsh(sexp)> ")
  (define-values (st8 _fx8)
    (repl-handle-event st7 (key-event 'backspace no-mods)))
  (check-equal? (buoy-input-mode (repl-state-buoy st8)) 'sexp)
  (check-equal? (buoy-prompt (repl-state-buoy st8)) "magicsh(sexp)> ")

  ;; bare identifier submits in s-exp mode
  (define st9 (type-text st0 "a"))
  (define-values (st10 fx10)
    (repl-handle-event st9 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st10) 'running)
  (check-equal? (run-sexp-effect-source
                 (car (effects-of fx10 run-sexp-effect?)))
                "a"))

(test-case "buoy renders s-exp bracket faces"
  (define st0 (to-mode (make-repl-state 24 80 0 0 #:prompt "$ ") 'sexp))
  (define st1 (type-text st0 "(a"))
  (define-values (_st fx) (repl-handle-event st1 (key-event #\) no-mods)))
  (define ops
    (append*
     (for/list ([fx1 (in-list fx)]
                #:when (write-ops-effect? fx1))
       (write-ops-effect-ops fx1))))
  (check-true (ormap (λ (o) (eq? (op-kind o) 'styled-text)) ops))
  ;; closing bracket match face is bold; raw op face has bold attribute
  (check-true
   (ormap (λ (o)
            (and (eq? (op-kind o) 'styled-text)
                 (let ([f (cadr (op-args o))])
                   (and (face? f) (memq 'bold (face-attrs f)) #t))))
          ops)))
