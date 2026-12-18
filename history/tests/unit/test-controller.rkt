#lang racket

;;; Unit tests for pure keymap/commands/hooks/multi-cursor editing.

(require rackunit
         (only-in tui
                  mods no-mods key-event paste-event resize-event mouse-event
                  mods-ctrl? mods-alt? mods-shift?)
         (only-in "../../magicsh/ui/buoy/state.rkt"
                  make-buoy buoy-editor buoy-set-input-mode)
         (only-in "../../magicsh/ui/buoy/event.rkt"
                  buoy-dispatch-event)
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

(define (apply-command st cmd)
  (transition-state (editor-run-command st cmd 'test)))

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

(test-case "newline uses syntax indentation"
  ;; s-exp: opening a bracket in the prefix adds one 2-space level
  (define st0 (editor-set-text (default-editor) "  (foo"))
  (define st1 (editor-insert-newline st0 'sexp))
  (check-equal? (editor-text st1) "  (foo\n    ")
  (check-equal? (caret-pos st1) '(1 4))
  ;; shell: no bracket context preserves tabs/spaces verbatim
  (define st2 (editor-set-text (default-editor) "\t  bar"))
  (define st3 (editor-insert-newline st2 'shell))
  (check-equal? (editor-text st3) "\t  bar\n\t  ")
  ;; empty / unindented line inserts a bare newline
  (define st4 (editor-insert-newline (editor-set-text (default-editor) "abc")))
  (check-equal? (editor-text st4) "abc\n")
  (check-equal? (caret-pos st4) '(1 0))
  ;; Alt+Enter uses the same indented newline command
  (define c (cell (editor-set-text (default-editor) "  abc")))
  (send-key! c 'enter (mods #f #t #f))
  (check-equal? (editor-text (cell-state c)) "  abc\n  ")
  ;; selection replacement also gets the source line indentation
  (define st5 (editor-set-selections
               (editor-set-text (default-editor) "  abcdef")
               (selections-one (make-selection (pt 0 3) (pt 0 5)))))
  (check-equal? (editor-text (editor-insert-newline st5 'shell)) "  a\n  def"))


(test-case "Tab inserts two spaces in editing mode"
  (define c (cell (default-editor)))
  (send-key! c 'tab)
  (check-equal? (editor-text (cell-state c)) "  ")
  (check-equal? (caret-pos (cell-state c)) '(0 2))
  ;; multi-cursor inserts two spaces at each caret
  (define st0 (editor-set-selections
               (editor-set-text (default-editor) "ab")
               (make-selections (list (caret (pt 0 0)) (caret (pt 0 2))) 0)))
  (check-equal? (editor-text (apply-command st0 command-insert-tab)) "  ab  "))

(test-case "key spec parsing supports C- and M- chords"
  (define-values (k1 m1) (parse-key-spec "C-M-x"))
  (check-equal? k1 #\x)
  (check-true (mods-ctrl? m1))
  (check-true (mods-alt? m1))
  (define-values (k2 m2) (parse-key-spec "M-b"))
  (check-equal? k2 #\b)
  (check-false (mods-ctrl? m2))
  (check-true (mods-alt? m2))
  (define-values (k3 m3) (parse-key-spec "S-left"))
  (check-equal? k3 'left)
  (check-true (mods-shift? m3))
  (define kb (binding "C-M-t" (λ (st ev) st)))
  (check-true (key-binding? kb))
  (check-equal? (key-binding-key kb) #\t)
  (check-true (mods-ctrl? (key-binding-mods kb)))
  (check-true (mods-alt? (key-binding-mods kb)))
  ;; compile-keymap accepts string-spec bindings
  (define km (compile-keymap (list (binding "C-M-x"
                                             (λ (st ev) (editor-insert st "X"))))))
  (define st (editor-dispatch-event
              (editor-set-keymap (default-editor) km)
              (key-event #\x (mods #t #t #f))))
  (check-equal? (editor-text (transition-state st)) "X"))

(test-case "layered input-mode keymap: mode -> editor -> global fallback"
  (define (ins-command text)
    (make-command 'ins (λ (st ev) (outcome-transition (editor-insert st text) 'handled))))
  (define base default-layered-keymap)
  (define km
    (layered-keymap-bind
     (layered-keymap-bind
      (layered-keymap-bind
       (layered-keymap-bind
        (layered-keymap-bind base 'shell #\x ctrl-alt-mods (ins-command "S"))
        'sexp #\x ctrl-alt-mods (ins-command "X"))
       'editor #\j alt-mods (ins-command "E"))
      'shell #\j alt-mods (ins-command "s"))
     'global #\q ctrl-mods (ins-command "G")))
  (define st0 (editor-set-keymap (default-editor) km))
  (define ctrl-alt (mods #t #t #f))
  (define alt (mods #f #t #f))
  (define ctrl (mods #t #f #f))
  ;; mode-specific C-M chord
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st0 (key-event #\x ctrl-alt) 'shell)))
                "S")
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st0 (key-event #\x ctrl-alt) 'sexp)))
                "X")
  ;; shell layer shadows editor M-j, sexp falls back to editor M-j
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st0 (key-event #\j alt) 'shell)))
                "s")
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st0 (key-event #\j alt) 'sexp)))
                "E")
  ;; global fallback works from both modes
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st0 (key-event #\q ctrl) 'shell)))
                "G")
  ;; flat keymap still works (backward compatible)
  (define flat (compile-keymap (list (binding #\X ctrl (ins-command "F")))))
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event
                               (editor-set-keymap (default-editor) flat)
                               (key-event #\x ctrl) 'shell)))
                "F")
  ;; editor-bind-key can target a layer
  (define st-bind (editor-bind-key st0 #\k ctrl-alt (ins-command "L") 'shell))
  (check-equal? (editor-text (transition-state
                              (editor-dispatch-event st-bind (key-event #\k ctrl-alt) 'shell)))
                "L")
  (check-equal? (transition-outcome
                 (editor-dispatch-event st-bind (key-event #\k ctrl-alt) 'sexp))
                'unhandled))

(test-case "buoy dispatch selects keymap layer from current input mode"
  (define (ins-command text)
    (make-command 'ins (λ (st ev) (outcome-transition (editor-insert st text) 'handled))))
  (define km
    (layered-keymap-bind
     (layered-keymap-bind default-layered-keymap
                          'shell #\x ctrl-alt-mods (ins-command "S"))
     'sexp #\x ctrl-alt-mods (ins-command "X")))
  (define ed (editor-set-keymap (default-editor) km))
  (define b0 (make-buoy 8 40 0 0 "$ " 0 ed))
  (define-values (b1 _tr1)
    (buoy-dispatch-event b0 (key-event #\x (mods #t #t #f))))
  (check-equal? (editor-text (buoy-editor b1)) "S")
  (define b-shell (buoy-set-input-mode b0 'shell #f))
  (define b-sexp (buoy-set-input-mode b0 'sexp #t))
  (define-values (b2 _tr2)
    (buoy-dispatch-event b-sexp (key-event #\x (mods #t #t #f))))
  (check-equal? (editor-text (buoy-editor b2)) "X")
  (define-values (b3 _tr3)
    (buoy-dispatch-event b-shell (key-event #\x (mods #t #t #f))))
  (check-equal? (editor-text (buoy-editor b3)) "S"))

(test-case "current-default-keymap installs user layered bindings"
  (define custom
    (layered-keymap-bind default-layered-keymap 'editor #\j alt-mods
                         (λ (st ev) (editor-insert st "!"))))
  (parameterize ([current-default-keymap custom])
    (define ed (default-editor))
    (define tr (editor-dispatch-event ed (key-event #\j (mods #f #t #f))))
    (check-equal? (editor-text (transition-state tr)) "!")))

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
