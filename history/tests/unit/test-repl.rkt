#lang racket

;;; Unit tests for the pure REPL state machine and explicit effect descriptions.

(require rackunit
         racket/list
         (only-in tui key-event no-mods mods resize-event)
         "../../magicsh/repl/state.rkt"
         "../../magicsh/repl/effects.rkt"
         "../../magicsh/ui/workspace.rkt"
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
         "../../magicsh/editor/sexp-scan.rkt"
         "../../magicsh/ui/op.rkt")

(define (effect-kind? e pred) (and (pred e) #t))

(define (send-event st ev)
  (repl-handle-event st ev))

(define (type-text st s)
  (for/fold ([st st]) ([ch (in-string s)])
    (define-values (st* fx)
      (send-event st (key-event ch no-mods)))
    st*))

(define (ops-of effects)
  (append*
   (for/list ([fx (in-list effects)]
              #:when (write-ops-effect? fx))
     (write-ops-effect-ops fx))))

(define (has-effect? effects pred)
  (ormap pred effects))

(define (ops? x)
  (and (list? x) (andmap op? x)))

(test-case "initial render plan"
  (define st (make-repl-state 24 80 0 0))
  (define-values (st1 fx) (repl-start st))
  (check-equal? (repl-state-mode st1) 'editing)
  (check-true (has-effect? fx write-ops-effect?))
  (check-true (has-effect? fx flush-effect?))
  (check-true (and (ops? (ops-of fx)) (not (null? (ops-of fx)))))
  (define ops (ops-of fx))
  (check-true (ormap (λ (o) (equal? o (op-text "$ "))) ops)))


(test-case "typing and submit emit effect data"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define st1 (type-text st0 "echo hi"))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st1))) "echo hi")
  (define-values (st2 fx)
    (send-event st1 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st2) 'running)
  (check-true (has-effect? fx run-command-effect?))
  (define run-fx (ormap (λ (x) (and (run-command-effect? x) x)) fx))
  (check-equal? (run-command-effect-source run-fx) "echo hi")
  (check-true (has-effect? fx write-ops-effect?))
  (check-true (ormap (λ (o) (equal? o (op-newline))) (ops-of fx)))
  (check-false (buoy-active? (repl-state-buoy st2))))

(test-case "incomplete input continues on next line"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define st1 (type-text st0 "echo \"abc"))
  (define-values (st2 fx)
    (send-event st1 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st2) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st2)))
                "echo \"abc\n")
  (check-false (has-effect? fx run-command-effect?))
  (check-true (has-effect? fx flush-effect?)))

(test-case "continuation newline preserves leading indentation"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define st1 (type-text st0 "  echo \"abc"))
  (define-values (st2 fx)
    (send-event st1 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st2) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st2)))
                "  echo \"abc\n  ")
  (check-false (has-effect? fx run-command-effect?)))

(test-case "Tab inserts two spaces in shell and s-exp editing modes"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define-values (st1 _fx1) (send-event st0 (key-event 'tab no-mods)))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st1))) "  ")
  ;; Ctrl+T -> locked s-exp mode; Tab still inserts two spaces
  (define-values (st2 _fx2)
    (send-event st1 (key-event #\t (mods #t #f #f))))
  (define-values (st3 _fx3) (send-event st2 (key-event 'tab no-mods)))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st3))) "    ")
  ;; locked s-exp mode: Enter on indentation-only line also keeps indenting
  (define-values (st3e _fx3e) (send-event st3 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st3e) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st3e)))
                "    \n")
  ;; Enter on a Tab-indented whitespace-only shell line keeps editing and
  ;; inserts a newline with the same indentation (does not discard input).
  (define-values (st4 _fx4) (send-event (make-repl-state 24 80 0 0 #:prompt "$ ")
                                      (key-event 'tab no-mods)))
  (define-values (st5 _fx5) (send-event st4 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st5) 'editing)
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st5))) "  \n  "))

(test-case "empty submit resets prompt without running command"
  (define st0 (make-repl-state 24 80 0 0))
  (define-values (st1 fx) (send-event st0 (key-event 'enter no-mods)))
  (check-equal? (repl-state-mode st1) 'editing)
  (check-false (has-effect? fx run-command-effect?))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st1))) "")
  (check-true (has-effect? fx write-ops-effect?)))

(test-case "cancel resets input"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define st1 (type-text st0 "draft"))
  (define-values (st2 fx)
    (send-event st1 (key-event #\C (mods #t #f #f))))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st2))) "")
  (check-equal? (repl-state-mode st2) 'editing)
  (check-false (has-effect? fx run-command-effect?))
  (check-true (has-effect? fx flush-effect?)))

(test-case "synthetic command-finished and cursor events drive state machine"
  (define st0 (make-repl-state 24 80 0 0 #:prompt "$ "))
  (define-values (st1 fx1)
    (send-event st0 (command-finished-event #f)))
  (check-equal? (repl-state-mode st1) 'reclaiming)
  (check-true (has-effect? fx1 query-cursor-effect?))
  (define-values (st2 fx2)
    (send-event st1 (cursor-result-event #t 3 0)))
  (check-equal? (repl-state-mode st2) 'editing)
  (check-equal? (buoy-row (repl-state-buoy st2)) 3)
  (check-false (ormap (λ (o) (equal? o (op-newline))) (ops-of fx2)))
  (define-values (st3 fx3)
    (send-event st2 (command-finished-event #f)))
  (define-values (st4 fx4)
    (send-event st3 (cursor-result-event #t 4 5)))
  (check-equal? (buoy-row (repl-state-buoy st4)) 5)
  (check-true (ormap (λ (o) (equal? o (op-newline))) (ops-of fx4)))
  ;; exit code path
  (define-values (st5 fx5)
    (send-event st4 (command-finished-event 7)))
  (check-equal? (repl-state-mode st5) 'exiting)
  (check-equal? (repl-state-exit-code st5) 7)
  (define exit-fx (ormap (λ (x) (and (exit-effect? x) x)) fx5))
  (check-equal? (exit-effect-code exit-fx) 7))

(test-case "resize event updates buoy and renders"
  (define st0 (make-repl-state 24 80 2 0 #:prompt "$ "))
  (define-values (st1 fx)
    (send-event st0 (resize-event 10 40)))
  (check-equal? (list (buoy-rows (repl-state-buoy st1))
                      (buoy-cols (repl-state-buoy st1)))
                '(10 40))
  (check-true (has-effect? fx write-ops-effect?)))

(test-case "repl exposes input-time workspace geometry"
  (define st (make-repl-state 24 80 1 0 #:prompt "$ " #:reserve 4))
  (define ws (repl-workspace st))
  (check-equal? (call-with-values (λ () (workspace-terminal-size ws)) list)
                '(24 80))
  (check-equal? (call-with-values (λ () (workspace-available-size ws)) list)
                '(80 20))
  (check-equal? (workspace-input-window-rect ws) (rect 0 0 80 20)))

(test-case "job notice event prints above live input and preserves buffer"
  (define st0 (make-repl-state 10 40 2 0 #:prompt "$ "))
  (define st1 (type-text st0 "draft"))
  (define-values (st2 fx)
    (send-event st1 (job-notice-event (list "[1] Done    sleep 1"))))
  (define ops (ops-of fx))
  (check-true (ormap (λ (o) (equal? o (op-text "[1] Done    sleep 1"))) ops))
  (check-equal? (editor-text (buoy-editor (repl-state-buoy st2))) "draft")
  (check-equal? (buoy-row (repl-state-buoy st2)) 3))
