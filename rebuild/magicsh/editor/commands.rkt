#lang racket

;;; rebuild/magicsh/editor/commands.rkt - built-in editor commands and default keymap

(require racket/list
         (only-in tui mods no-mods key-event? key-event-key)
         "command.rkt"
         "model.rkt"
         "keymap.rkt"
         "state.rkt"
         "edit.rkt"
         "motion.rkt")

(provide
 default-key-bindings default-keymap
 default-keymap-layers default-layered-keymap
 current-default-keymap default-editor
 command-insert command-insert-newline command-insert-tab
 command-backspace command-delete
 command-left command-right command-up command-down command-home command-end
 command-select-left command-select-right command-select-up command-select-down
 command-select-home command-select-end
 command-word-left command-word-right
 command-select-word-left command-select-word-right
 command-delete-word-backward command-delete-word-forward
 command-doc-start command-doc-end
 command-select-doc-start command-select-doc-end
 command-kill-to-end command-kill-to-start
 command-submit command-cancel command-toggle-input-mode)

(define (run-hook-submit st)
  (define res (invoke-hook st 'on-submit '()))
  (outcome-transition st (if (eq? res 'continue) 'continue 'submit)))

(define (run-hook-cancel st)
  (define res (invoke-hook st 'on-cancel '()))
  (if (eq? res 'continue)
      (outcome-transition st 'continue)
      (outcome-transition (editor-reset-empty st) 'cancel)))

(define (command-from-pure name f)
  (make-command name
    (λ (st arg)
      (outcome-transition (f st) 'handled))))

(define command-insert
  (make-command 'insert
    (λ (st arg)
      (define text
        (cond
          [(string? arg) arg]
          [(char? arg) (string arg)]
          [(key-event? arg)
           (define k (key-event-key arg))
           (if (char? k) (string k) "")]
          [else ""]))
      (outcome-transition (editor-insert-typed st text) 'handled))))

(define command-insert-newline
  (command-from-pure 'insert-newline
    (λ (st) (editor-insert-newline st (current-input-mode)))))

;; Tab in editing mode inserts two spaces (same default as edit-tui).
(define command-insert-tab
  (command-from-pure 'insert-tab
    (λ (st) (editor-insert st "  "))))

(define command-backspace
  (command-from-pure 'backspace editor-backspace))

(define command-delete
  (command-from-pure 'delete editor-delete-forward))

(define (movement-command name dir extend?)
  (make-command name
    (λ (st arg)
      (outcome-transition (editor-move st dir extend?) 'handled))))

(define command-left  (movement-command 'left  'left  #f))
(define command-right (movement-command 'right 'right #f))
(define command-up    (movement-command 'up    'up    #f))
(define command-down  (movement-command 'down  'down  #f))
(define command-home  (movement-command 'home  'home  #f))
(define command-end   (movement-command 'end   'end   #f))

(define command-select-left  (movement-command 'select-left  'left  #t))
(define command-select-right (movement-command 'select-right 'right #t))
(define command-select-up    (movement-command 'select-up    'up    #t))
(define command-select-down  (movement-command 'select-down  'down  #t))
(define command-select-home  (movement-command 'select-home  'home  #t))
(define command-select-end   (movement-command 'select-end   'end   #t))

(define command-word-left  (movement-command 'word-left  'word-left  #f))
(define command-word-right (movement-command 'word-right 'word-right #f))
(define command-select-word-left
  (movement-command 'select-word-left 'word-left #t))
(define command-select-word-right
  (movement-command 'select-word-right 'word-right #t))
(define command-doc-start (movement-command 'doc-start 'doc-start #f))
(define command-doc-end   (movement-command 'doc-end   'doc-end   #f))
(define command-select-doc-start
  (movement-command 'select-doc-start 'doc-start #t))
(define command-select-doc-end
  (movement-command 'select-doc-end 'doc-end #t))

(define command-delete-word-backward
  (command-from-pure 'delete-word-backward editor-delete-word-backward))
(define command-delete-word-forward
  (command-from-pure 'delete-word-forward editor-delete-word-forward))

(define command-kill-to-end
  (command-from-pure 'kill-to-end editor-kill-to-end))
(define command-kill-to-start
  (command-from-pure 'kill-to-start editor-kill-to-start))

(define command-submit
  (make-command 'submit (λ (st arg) (run-hook-submit st))))
(define command-cancel
  (make-command 'cancel (λ (st arg) (run-hook-cancel st))))

(define command-toggle-input-mode
  (make-command 'toggle-input-mode
    (λ (st arg) (outcome-transition st 'toggle-input-mode))))

;; ── declarative default keybindings ───────────────────────────────────

(define (build-default-bindings)
  (define ctrl (mods #t #f #f))
  (define alt (mods #f #t #f))
  (define shift (mods #f #f #t))
  (define ctrl-shift (mods #t #f #t))
  (list
   (binding 'enter no-mods command-submit)
   (binding 'enter alt command-insert-newline)
   (binding 'tab no-mods command-insert-tab)
   (binding 'backspace no-mods command-backspace)
   (binding 'del no-mods command-delete)
   (binding 'left no-mods command-left)
   (binding 'right no-mods command-right)
   (binding 'up no-mods command-up)
   (binding 'down no-mods command-down)
   (binding 'home no-mods command-home)
   (binding 'end no-mods command-end)
   (binding 'left shift command-select-left)
   (binding 'right shift command-select-right)
   (binding 'up shift command-select-up)
   (binding 'down shift command-select-down)
   (binding 'home shift command-select-home)
   (binding 'end shift command-select-end)
   (binding #\A ctrl command-home)
   (binding #\E ctrl command-end)
   (binding #\B ctrl command-left)
   (binding #\F ctrl command-right)
   (binding #\D ctrl command-delete)
   (binding #\K ctrl command-kill-to-end)
   (binding #\U ctrl command-kill-to-start)
   (binding #\C ctrl command-cancel)
   ;; word/doc navigation & deletion
   (binding 'left ctrl command-word-left)
   (binding 'right ctrl command-word-right)
   (binding 'left alt command-word-left)
   (binding 'right alt command-word-right)
   (binding #\b alt command-word-left)
   (binding #\f alt command-word-right)
   (binding 'left ctrl-shift command-select-word-left)
   (binding 'right ctrl-shift command-select-word-right)
   (binding 'home ctrl command-doc-start)
   (binding 'end ctrl command-doc-end)
   (binding 'home ctrl-shift command-select-doc-start)
   (binding 'end ctrl-shift command-select-doc-end)
   (binding 'backspace ctrl command-delete-word-backward)
   (binding 'backspace alt command-delete-word-backward)
   (binding #\W ctrl command-delete-word-backward)
   (binding 'del ctrl command-delete-word-forward)
   (binding #\d alt command-delete-word-forward)
   ;; explicit shell <-> s-exp input mode switch
   (binding #\T ctrl command-toggle-input-mode)))

(define default-key-bindings (build-default-bindings))
(define default-keymap (compile-keymap default-key-bindings))

;; Layered input-mode keymap: shell/sexp mode layers shadow the common editor
;; layer, which shadows global.  Mode layers start empty so config can add
;; mode-specific C-/M- bindings without disturbing the other mode.
(define default-keymap-layers
  (hash 'shell (make-keymap)
        'sexp (make-keymap)
        'editor default-keymap
        'global (make-keymap)))

(define default-layered-keymap (make-layered-keymap default-keymap-layers))

;; Runner/config can parameterize this to install user key bindings.
(define current-default-keymap (make-parameter default-layered-keymap))

(define (default-editor)
  (editor-state (document-empty)
                (selections-one (caret (make-point 0 0)))
                (current-default-keymap)
                (hash)
                #f))
