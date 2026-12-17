#lang racket

;;; Unit tests for pure keymap/commands/hooks/multi-cursor editing.

(require rackunit
         (only-in tui
                  mods no-mods key-event paste-event resize-event mouse-event
                  mods-ctrl? mods-alt? mods-shift?)
         "../../magicsh/editor/model.rkt"
         "../../magicsh/editor/command.rkt"
         "../../magicsh/editor/keymap.rkt"
         "../../magicsh/editor/state.rkt"
         "../../magicsh/editor/edit.rkt"
         "../../magicsh/editor/motion.rkt"
         "../../magicsh/editor/commands.rkt"
         "../../magicsh/editor/dispatch.rkt")

(define (pt l c) (make-point l c))
(define (p->l p) (list (point-line p) (point-column p)))
(define (caret-pos st) (p->l (selection-point (editor-primary st))))
(define (carets st)
  (map (λ (s) (p->l (selection-point s)))
       (selections-items (editor-selections st))))

;; Mutable test cell holding the current pure editor-state.
(struct cell (state) #:mutable)

(define (send-key! c key [m no-mods])
  (define tr (editor-dispatch-event (cell-state c) (key-event key m)))
  (set-cell-state! c (transition-state tr))
  tr)

(define (dispatch! c ev)
  (define tr (editor-dispatch-event (cell-state c) ev))
  (set-cell-state! c (transition-state tr))
  tr)

(test-case "typing and basic editing (pure transitions)"
  (define c (cell (default-editor)))
  (for ([ch (in-string "hello")]) (send-key! c ch))
  (check-equal? (editor-text (cell-state c)) "hello")
  (check-equal? (caret-pos (cell-state c)) '(0 5))
  (check-equal? (editor-revision (cell-state c)) 5)
  (send-key! c 'left)
  (send-key! c 'left)
  (check-equal? (caret-pos (cell-state c)) '(0 3))
  (set-cell-state! c (editor-backspace (cell-state c)))
  (check-equal? (editor-text (cell-state c)) "helo")
  (check-equal? (caret-pos (cell-state c)) '(0 2))
  (set-cell-state! c (editor-delete-forward (cell-state c)))
  (check-equal? (editor-text (cell-state c)) "heo")
  (check-equal? (editor-revision (cell-state c)) 7))

(test-case "ctrl letters and word navigation"
  (define ctrl (mods #t #f #f))
  (define c (cell (editor-set-text (default-editor) "hello world")))
  (send-key! c 'left ctrl) ; Ctrl+Left
  (check-equal? (caret-pos (cell-state c)) '(0 6))
  (send-key! c 'left ctrl)
  (check-equal? (caret-pos (cell-state c)) '(0 0))
  (send-key! c 'right ctrl)
  (check-equal? (caret-pos (cell-state c)) '(0 5))
  (send-key! c 'right ctrl)
  (check-equal? (caret-pos (cell-state c)) '(0 11))
  ;; lowercase ctrl letter normalizes to uppercase binding
  (set-cell-state! c (editor-set-text (cell-state c) "abc"))
  (send-key! c #\a ctrl)
  (check-equal? (caret-pos (cell-state c)) '(0 0))
  (send-key! c 'end ctrl)
  (check-equal? (caret-pos (cell-state c)) '(0 3))
  ;; Ctrl+W / Ctrl+Backspace / Alt+d
  (set-cell-state! c (editor-set-text (cell-state c) "one two three"))
  (send-key! c #\W ctrl)
  (check-equal? (editor-text (cell-state c)) "one two ")
  (send-key! c 'backspace ctrl)
  (check-equal? (editor-text (cell-state c)) "one ")
  (send-key! c 'home ctrl)
  (send-key! c #\d (mods #f #t #f))
  (check-equal? (editor-text (cell-state c)) " "))

(test-case "multi-cursor editing"
  (define st (editor-set-text (default-editor) "abcdef"))
  (define st1 (editor-set-selections
               st (make-selections (list (caret (pt 0 1)) (caret (pt 0 4))) 0)))
  (define st2 (editor-insert st1 "X"))
  (check-equal? (editor-text st2) "aXbcdXef")
  (check-equal? (carets st2) '((0 2) (0 6)))
  (define st3 (editor-set-text (default-editor) "abcdef"))
  (define st4 (editor-set-selections
               st3 (make-selections (list (caret (pt 0 1)) (caret (pt 0 4))) 0)))
  (define st5 (editor-backspace st4))
  (check-equal? (editor-text st5) "bcef")
  (check-equal? (carets st5) '((0 0) (0 2))))

(test-case "hooks are pure state configuration"
  (define changes '())
  (define st
    (editor-set-hook (default-editor) 'on-change
                     (λ (s chs) (set! changes (append changes chs)))))
  (define st1 (editor-insert st "ab"))
  (check-equal? (length changes) 1)
  (define tr-left (editor-dispatch-event st1 (key-event 'left no-mods)))
  (check-equal? (length changes) 1)
  (define st2 (transition-state tr-left))
  (define st3 (editor-backspace st2))
  (check-equal? (length changes) 2)
  ;; submit / cancel
  (define tr-submit (editor-dispatch-event st3 (key-event 'enter no-mods)))
  (check-equal? (transition-outcome tr-submit) 'submit)
  (define st-cont
    (editor-set-hook st3 'on-submit (λ (s) 'continue)))
  (check-equal? (transition-outcome
                 (editor-dispatch-event st-cont (key-event 'enter no-mods)))
                'continue)
  (define st-draft (editor-set-text st-cont "draft"))
  (define tr-cancel
    (editor-dispatch-event st-draft (key-event #\C (mods #t #f #f))))
  (check-equal? (transition-outcome tr-cancel) 'cancel)
  (check-equal? (editor-text (transition-state tr-cancel)) "")
  (define st-draft2 (editor-set-text st-cont "draft2"))
  (define st-cancel-hook
    (editor-set-hook st-draft2 'on-cancel (λ (s) 'continue)))
  (define tr-cancel2
    (editor-dispatch-event st-cancel-hook (key-event #\C (mods #t #f #f))))
  (check-equal? (editor-text (transition-state tr-cancel2)) "draft2")
  (check-equal? (transition-outcome tr-cancel2) 'continue))

(test-case "declarative key binding table and lambda bindings"
  (check-true (list? default-key-bindings))
  (check-true (andmap key-binding? default-key-bindings))
  (define ctrl (mods #t #f #f))
  ;; a plain (state, event) -> state lambda works directly in the table
  (define custom
    (compile-keymap
     (cons (binding #\X ctrl (λ (st ev) (editor-insert st "!")))
           default-key-bindings)))
  (define st0 (editor-set-keymap (default-editor) custom))
  (define tr (editor-dispatch-event st0 (key-event #\X ctrl)))
  (check-equal? (editor-text (transition-state tr)) "!")
  (check-equal? (transition-outcome tr) 'handled)
  ;; override via keymap+ and editor-bind-key (pure)
  (define st1 (editor-bind-key (default-editor) #\Z ctrl
                               (λ (st ev)
                                 (transition st 'handled (list 'ping)))))
  (define tr2 (editor-dispatch-event st1 (key-event #\z ctrl)))
  (check-equal? (transition-outcome tr2) 'handled)
  (check-equal? (transition-effects tr2) '(ping))
  (check-equal? (editor-text (transition-state tr2)) ""))

(test-case "paste and resize hooks"
  (define c (cell (default-editor)))
  (dispatch! c (paste-event (string->bytes/utf-8 "abc") "abc"))
  (check-equal? (editor-text (cell-state c)) "abc")
  (set-cell-state! c (editor-set-text (cell-state c) ""))
  (set-cell-state! c (editor-set-hook (cell-state c) 'on-paste
                                 (λ (s bytes text) (string-upcase text))))
  (dispatch! c (paste-event (string->bytes/utf-8 "abc") "abc"))
  (check-equal? (editor-text (cell-state c)) "ABC")
  (set-cell-state! c (editor-set-text (cell-state c) ""))
  (set-cell-state! c (editor-set-hook (cell-state c) 'on-paste
                                 (λ (s bytes text) 'ignore)))
  (dispatch! c (paste-event (string->bytes/utf-8 "abc") "abc"))
  (check-equal? (editor-text (cell-state c)) "")
  (define seen #f)
  (set-cell-state! c (editor-set-hook (cell-state c) 'on-resize
                                 (λ (s r c) (set! seen (list r c)))))
  (define tr-resize (dispatch! c (resize-event 30 100)))
  (check-equal? (transition-outcome tr-resize) 'resize)
  (check-equal? seen '(30 100)))
