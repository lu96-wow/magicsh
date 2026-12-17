#lang racket

;;; Unit tests for styled lines/attribute tracks, viewports, panels/composition,
;;; line-based frame refresh, and input-time workspace geometry.

(require rackunit
         racket/list
         "../../magicsh/ui/styled.rkt"
         "../../magicsh/ui/geometry.rkt"
         "../../magicsh/ui/viewport.rkt"
         "../../magicsh/ui/panel.rkt"
         "../../magicsh/ui/frame.rkt"
         "../../magicsh/ui/workspace.rkt"
         "../../magicsh/ui/op.rkt"
         "../../magicsh/render/sink.rkt")

(define red (make-face #:fg 'red #:attrs '(bold)))
(define blue-bg (make-face #:fg (rgb 1 2 3) #:bg 42 #:attrs '(underline)))

(test-case "styled lines: text + parallel face track"
  (define l (styled-line-from-string "abc"))
  (check-false (styled-line-faces l)) ; lazy default track
  (define l2 (styled-line-fill l 1 3 red))
  (check-equal? (styled-line-face l2 0) #f)
  (check-equal? (styled-line-face l2 1) red)
  (check-equal? (styled-line-face l2 2) red)
  (check-equal? (styled-line->string (styled-line-substring l2 1 2)) "b")
  (check-equal? (styled-line-face (styled-line-substring l2 1 2) 0) red)
  (define l3 (styled-line-map-faces l (λ (f i ch) (and (char=? ch #\b) red))))
  (check-equal? (styled-line-face l3 1) red)
  (check-equal? (styled-line-face l3 0) #f)
  (define joined (styled-line-append l2 (styled-line-from-string "d")))
  (check-equal? (styled-line->string joined) "abcd")
  (check-equal? (styled-line-face joined 3) #f)
  ;; stream normalization: CRLF/CR -> LF logical lines
  (check-equal? (map styled-line->string
                     (string->styled-lines "a\r\nb\rc\n"))
                '("a" "b" "c" "")))

(test-case "semantic faces serialize only at the sink"
  (check-equal? (ops->bytes (list (op-styled-text "X" red)))
                #"\e[1;31mX\e[0m")
  (check-equal? (ops->bytes (list (op-styled-text "Y" blue-bg)))
                #"\e[4;38;2;1;2;3;48;5;42mY\e[0m")
  (check-equal? (ops->bytes (list (op-text "plain"))) #"plain"))

(test-case "viewport wrap/clip projection and wide characters"
  (define lines
    (vector (styled-line-from-string "$ 中中")
            (styled-line-from-string "abc")))
  (check-equal? (map (λ (p) (cons (car p) (cdr p)))
                     (wrap-segments "$ 中中" 5))
                '((0 . 4) (4 . 6)))
  (let-values ([(r c) (line-cursor-position "abc" 5 3)])
    (check-equal? (list r c) '(0 3)))
  (let-values ([(r c) (line-cursor-position "$ abc" 5 5)])
    (check-equal? (list r c) '(1 0)))
  (define vp (make-viewport lines 0 0 0 5 2 'wrap))
  (define vrows (viewport-vrows vp))
  (define rows (project-vrows lines vrows 5))
  (check-equal? (map (λ (runs) (string-join (map run-text runs) ""))
                     (vector->list rows))
                '("$ 中" "中"))
  ;; clip viewport uses left-column; wide glyph crossing right edge is dropped
  (define vpc (make-viewport (vector (styled-line-from-string "a中b")) 0 0 1 2 1 'clip))
  (define rows-c (viewport-rows vpc))
  (check-equal? (map run-text (vector-ref rows-c 0)) '("中"))
  ;; faces project into runs
  (define fl (vector (styled-line-fill (styled-line-from-string "abc") 1 2 red)))
  (define fr (project-vrow fl (vrow 0 0 3) 3))
  (check-equal? (map run-face fr) (list #f red #f)))

(test-case "panel composition: floating window, depth, borders"
  (define base-row (list (make-run 0 "BASE" #f)))
  (define base (make-screen 8 3
                            (vector base-row base-row base-row)
                            (list (cursor 1 0 #t))
                            '()))
  (define content
    (make-screen 4 1 (vector (list (make-run 0 "WIN!" #f))) '() '()))
  (define p1
    (make-panel 'p1 (rect 2 0 4 1) #:deep 1 #:content content))
  (define p2
    (make-panel 'p2 (rect 0 2 4 1) #:deep 2 #:borders '(up down left right)
                #:content (make-screen 2 0 (vector) '() '())))
  (define composed (compose-panels base (list p1 p2)))
  (check-equal? (string-join (map run-text (screen-row composed 0)) "")
                "BAWIN!") ; p1 occludes columns 2..5 at row 0
  ;; p1 covers base cursor? base cursor at row1 col0 not covered -> kept
  (check-equal? (length (screen-cursors composed)) 1)
  ;; border panel at row2 col0..3: corners and top/bottom; content 0 height
  (define row2 (string-join (map run-text (screen-row composed 2)) ""))
  (check-equal? row2 "+--+")
  ;; covered cursor is dropped
  (define base2 (screen 8 3 (screen-rows base) (list (cursor 0 3 #t)) '()))
  (check-equal? (screen-cursors (compose-panels base2 (list p1))) '()))

(test-case "line-based frame refresh emits only dirty rows"
  (define row0 (list (make-run 0 "hello" #f)))
  (define row1 (list (make-run 0 "world" #f)))
  (define old (make-screen 5 2 (vector row0 row1) (list (cursor 0 4 #t)) '()))
  (define new
    (make-screen 5 2
                 (vector row0 (list (make-run 0 "WORLD" red)))
                 (list (cursor 0 4 #t)) '()))
  (define ops (render-frame-ops old new 0 0))
  ;; row 0 unchanged -> no move to row 0; row1 changed -> move row1 + styled text
  (check-equal? (car ops) (op-move 1 0))
  (check-true (ormap (λ (o) (equal? o (op-styled-text "WORLD" red))) ops))
  (check-equal? (last ops) (op-move 0 4))
  ;; shrink: row1 becomes empty -> row1 cleared with spaces width 5
  (define short (make-screen 5 2 (vector row0 '()) (list (cursor 0 4 #t)) '()))
  (define ops2 (render-frame-ops old short 0 0))
  (check-equal? (car ops2) (op-move 1 0))
  (check-true (ormap (λ (o) (equal? o (op-text "     "))) ops2))
  ;; scroll shift: old rows move up by 1, bottom becomes blank
  (define shifted (screen-shift-up old 1))
  (check-equal? (screen-row shifted 0) row1)
  (check-equal? (screen-row shifted 1) '()))

(test-case "input-time workspace geometry APIs"
  (define ws (make-workspace 24 80 #:reserve 4))
  (check-equal? (call-with-values (λ () (workspace-terminal-size ws)) list) '(24 80))
  (check-equal? (workspace-usable-rect ws) (rect 0 0 80 24))
  (check-equal? (workspace-input-window-rect ws) (rect 0 0 80 20))
  (check-equal? (call-with-values (λ () (workspace-available-size ws)) list) '(80 20))
  (check-equal? (call-with-values (λ () (workspace-live-anchor-abs ws 2 3)) list)
                '(2 3))
  (check-equal? (call-with-values (λ () (workspace-live-anchor-rel ws 2 3)) list)
                '(2 3))
  ;; custom usable area origin and input window offset
  (define ws2
    (make-workspace 24 80 #:usable-rect (rect 2 1 60 20)
                    #:input-window-rect (rect 3 2 50 15)))
  (check-equal? (call-with-values (λ () (workspace-live-anchor-abs ws2 4 5)) list)
                '(6 8))
  (check-equal? (call-with-values (λ () (workspace-live-anchor-rel ws2 4 5)) list)
                '(5 6))
  (check-equal? (workspace-viewport-screen-rect ws2 (rect 1 2 10 5))
                (rect 3 3 10 5)))
