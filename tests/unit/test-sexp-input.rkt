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

(define (effects-of fxs pred)
  (for/list ([fx (in-list fxs)] #:when (pred fx)) fx))

(test-case "input mode detection"
  (check-equal? (input-mode-of-text "") 'shell)
  (check-equal? (input-mode-of-text "   \n\t") 'shell)
  (check-equal? (input-mode-of-text "echo hi") 'shell)
  (check-equal? (input-mode-of-text "(") 'sexp)
  (check-equal? (input-mode-of-text "   \n (sh-run ...)") 'sexp)
  (check-equal? (input-mode-of-text "echo (x)") 'shell))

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

(test-case "cursor at document end helper"
  (check-true (cursor-at-document-end? "(a)" (cons 0 3)))
  (check-false (cursor-at-document-end? "(a)" (cons 0 2)))
  (check-true (cursor-at-document-end? "(a)\n(b)" (cons 1 3)))
  (check-false (cursor-at-document-end? "(a)\n(b)" (cons 0 3))))

(test-case "Enter submits s-exp only when balanced and cursor at end"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define st1 (type-text st0 "(+ 1 2)"))
  ;; prompt switches to s-exp mode prompt
  (check-equal? (buoy-prompt (repl-state-buoy st1)) "magicsh(sexp)> ")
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
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st4))) "(+ 1\n")
  (check-false (pair? (effects-of fx4 run-sexp-effect?)))
  (check-equal? (buoy-prompt (repl-state-buoy st4)) "magicsh(sexp)> ")

  ;; balanced but cursor in middle: Enter edits (newline), does not submit
  (define st5 (type-text st0 "(a b)"))
  (define-values (st6 fx6)
    (run-repl-events st5 (list (key-event 'left no-mods)
                               (key-event 'left no-mods)
                               (key-event 'enter no-mods))))
  (check-equal? (repl-state-mode st6) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st6))) "(a \nb)")
  (check-false (pair? (effects-of fx6 run-sexp-effect?)))

  ;; deleting leading '(' returns to shell mode and shell prompt
  (define st7 (type-text st0 "("))
  (check-equal? (buoy-prompt (repl-state-buoy st7)) "magicsh(sexp)> ")
  (define-values (st8 _fx8)
    (repl-handle-event st7 (key-event 'backspace no-mods)))
  (check-equal? (buoy-prompt (repl-state-buoy st8)) "$ "))

(test-case "buoy renders s-exp bracket faces"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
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
