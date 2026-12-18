#lang racket

;;; Headless tests for pure buoy layout/view plans and op serialization.

(require rackunit
         (only-in tui no-mods resize-event)
         "../../magicsh/ui/op.rkt"
         "../../magicsh/render/sink.rkt"
         "../../magicsh/ui/buoy/state.rkt"
         "../../magicsh/ui/buoy/view.rkt"
         "../../magicsh/ui/buoy/plans.rkt"
         "../../magicsh/ui/buoy/event.rkt"
         "../../magicsh/ui/geometry.rkt"
         "../../magicsh/ui/panel.rkt"
         "../../magicsh/editor/model.rkt"
         "../../magicsh/editor/state.rkt"
         "../../magicsh/editor/command.rkt"
         "../../magicsh/editor/commands.rkt"
         "../../magicsh/editor/edit.rkt"
         "../../magicsh/editor/dispatch.rkt")

(define (with-text b text)
  (buoy-set-editor b (editor-set-text (buoy-editor b) text)))

(define (ops-have? ops pred)
  (ormap pred ops))

(test-case "layout wrapping and cursor"
  (define b0 (make-buoy 10 5 0 0 "$ "))
  (define b (with-text b0 "中中"))
  (let-values ([(rows cr cc) (buoy-layout b)])
    (check-equal? rows '("$ 中" "中"))
    (check-equal? (list cr cc) '(1 2)))
  (define b2 (with-text b "abc"))
  (let-values ([(rows cr cc) (buoy-layout b2)])
    (check-equal? rows '("$ abc" ""))
    (check-equal? (list cr cc) '(1 0)))
  (define b3* (with-text b "abc\ndef"))
  (define b3 (buoy-set-editor
              b3* (editor-set-selections
                   (buoy-editor b3*)
                   (selections-one (caret (make-point 1 1))))))
  (let-values ([(rows cr cc) (buoy-layout b3)])
    (check-equal? rows '("$ abc" "def"))
    (check-equal? (list cr cc) '(1 1))))

(test-case "render plan emits owned ops and cursor move"
  (define b (with-text (make-buoy 8 20 3 0 "> ") "hi"))
  (define-values (ops b1) (buoy-render-plan b))
  (check-true (ops-have? ops (λ (o) (equal? o (op-move 3 0)))))
  (check-true (ops-have? ops (λ (o) (equal? o (op-text "> hi")))))
  (check-equal? (last ops) (op-move 3 4))
  (check-equal? (list (buoy-row b1) (buoy-height b1)) '(3 1)))

(test-case "render arbitrary column preserves left side"
  (define b (with-text (make-buoy 5 20 2 2 "> ") "x"))
  (define-values (ops b1) (buoy-render-plan b))
  (check-true (ops-have? ops (λ (o) (equal? o (op-move 2 2)))))
  (check-true (ops-have? ops (λ (o) (equal? o (op-text "> x")))))
  (check-equal? (last ops) (op-move 2 5))
  (check-equal? (buoy-col b1) 2))

(test-case "grow triggers minimal scroll and adjusts buoy row"
  (define b0 (with-text (make-buoy 6 8 2 0 "> ") (make-string 29 #\a)))
  (define-values (ops1 b1) (buoy-render-plan b0))
  (check-equal? (list (buoy-row b1) (buoy-height b1)) '(2 4))
  (define b2 (with-text b1 (make-string 30 #\a)))
  (define-values (ops2 b3) (buoy-render-plan b2))
  (check-equal? (list (buoy-row b3) (buoy-height b3)) '(1 5))
  (check-true (ops-have? ops2 (λ (o) (equal? o (op-scroll-up 1))))))

(test-case "shrink erases stale rows"
  (define b0 (with-text (make-buoy 8 20 2 0 "> ") (make-string 25 #\x)))
  (define-values (_ops b1) (buoy-render-plan b0))
  (check-equal? (buoy-height b1) 2)
  (define b2 (with-text b1 "xxxxx"))
  (define-values (ops b3) (buoy-render-plan b2))
  (check-equal? (buoy-height b3) 1)
  ;; second row must be cleared
  (check-true (ops-have? ops (λ (o) (equal? o (op-move 3 0))))))

(test-case "commit advances buoy and releases"
  (define b0 (with-text (make-buoy 8 20 2 0 "$ ") "echo hi"))
  (define-values (_ops b1) (buoy-render-plan b0))
  (define-values (ops b2) (buoy-commit-plan b1))
  (check-true (ops-have? ops (λ (o) (equal? o (op-newline)))))
  (check-equal? (buoy-row b2) 3)
  (check-equal? (buoy-height b2) 0)
  (check-false (buoy-active? b2))
  ;; commit at bottom scrolls
  (define c0 (with-text (make-buoy 4 10 3 0 "$ ") "x"))
  (define-values (_cops c1) (buoy-render-plan c0))
  (define-values (cops c2) (buoy-commit-plan c1))
  (check-true (ops-have? cops (λ (o) (equal? o (op-newline)))))
  (check-equal? (buoy-row c2) 3))

(test-case "reclaim adds newline only when mid-line"
  (define b (make-buoy 8 20 0 0 "$ "))
  (define-values (ops1 b1) (buoy-reclaim-plan b 3 0))
  (check-equal? ops1 '())
  (check-equal? (buoy-row b1) 3)
  (define-values (ops2 b2) (buoy-reclaim-plan b1 1 7))
  (check-equal? ops2 (list (op-newline)))
  (check-equal? (buoy-row b2) 2)
  (check-true (buoy-active? b2)))

(test-case "resize event updates buoy dims"
  (define b0 (make-buoy 8 20 1 0 "$ "))
  (define seen #f)
  (define b1 (buoy-set-editor
              b0 (editor-set-hook (buoy-editor b0) 'on-resize
                                  (λ (st r c) (set! seen (list r c))))))
  (define-values (b2 tr)
    (buoy-dispatch-event b1 (resize-event 6 10)))
  (check-equal? (transition-outcome tr) 'resize)
  (check-equal? seen '(6 10))
  (check-equal? (list (buoy-rows b2) (buoy-cols b2)) '(6 10)))

(test-case "semantic ops serialize at the sink"
  (define ops
    (list (op-move 1 2)
          (op-clear-eol)
          (op-text "中")
          (op-newline)
          (op-scroll-region 0 5)
          (op-scroll-up 2)
          (op-scroll-region-reset)))
  (check-equal? (ops->bytes ops)
                (bytes-append
                 #"\e[2;3H" #"\e[K"
                 (string->bytes/utf-8 "中")
                 #"\r\n"
                 #"\e[1;6r" #"\e[2S" #"\e[r"))
  ;; op sequences compose without touching a terminal
  (check-equal? (ops->bytes (ops-append (list (op-text "a"))
                                        (list (op-text "b"))))
                #"ab"))

(test-case "input frame can compose floating panels"
  (define b0 (with-text (make-buoy 8 20 3 0 "> ") "hi"))
  (define tip (make-screen 5 1 (vector (list (make-run 0 "TIP!!" #f))) '() '()))
  (define p (make-panel 'tip (rect 0 0 5 1) #:deep 5 #:content tip))
  (define-values (ops b1) (buoy-render-with-panels b0 (list p)))
  (check-true (ops-have? ops (λ (o) (equal? o (op-text "TIP!!")))))
  (check-true (ops-have? ops (λ (o) (equal? o (op-text "> hi")))))
  (check-equal? (last ops) (op-move 3 4))
  (check-equal? (buoy-row b1) 3))

(test-case "notice plan prints above prompt and preserves editor"
  (define b0 (with-text (make-buoy 6 20 2 0 "$ ") "draft"))
  (define-values (_ops0 b1) (buoy-render-plan b0))
  (define-values (nops b2) (buoy-notice-plan b1 (list "[1] Done    sleep 1")))
  (check-true (ops-have? nops (λ (o) (equal? o (op-text "[1] Done    sleep 1")))))
  (check-equal? (buoy-row b2) 3)
  (check-equal? (buoy-height b2) 0)
  (check-equal? (editor-text (buoy-editor b2)) "draft")
  (define-values (rops b3) (buoy-render-plan b2))
  (check-true (ops-have? rops (λ (o) (equal? o (op-text "$ draft")))))
  (check-equal? (buoy-row b3) 3))
