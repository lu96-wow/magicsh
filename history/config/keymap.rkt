#lang racket

;;; magicsh - user key binding configuration
;;;
;;; Keymaps are layered by input mode:
;;;   shell : shell -> editor -> global
;;;   sexp  : sexp  -> editor -> global
;;;
;;; More specific layers shadow less specific ones.  Bind keys with
;;; (binding key mods command) or the string spec form:
;;;
;;;   (binding "C-t" command-toggle-input-mode)
;;;   (binding "M-b" command-word-left)
;;;   (binding "C-M-x" my-command)
;;;   (binding "S-left" command-select-left)
;;;
;;; user-key-bindings entries are (list layer binding):
;;;   (list 'editor (binding "M-!" command-insert-tab))
;;;   (list 'shell  (binding "C-M-l" some-shell-command))
;;;   (list 'sexp   (binding "C-M-r" some-sexp-command))
;;;
;;; Layers: 'shell (shell input mode), 'sexp (s-exp input mode), 'editor
;;; (all editing), 'global (lowest fallback).

(require racket/list
         "../magicsh/editor/keymap.rkt"
         "../magicsh/editor/commands.rkt")

(provide user-key-bindings
         user-keymap)

;; Customize here.  Examples (uncomment / define your own command first):
;;   (binding "M-/" command-insert-tab)
;;   (binding "C-M-T" command-toggle-input-mode)
(define user-key-bindings
  '())

(define (apply-key-binding km entry)
  (define layer (car entry))
  (define kb (cadr entry))
  (unless (key-binding? kb)
    (error 'config-keymap "expected key-binding in entry: ~s" entry))
  (layered-keymap-bind km layer
                       (key-binding-key kb)
                       (key-binding-mods kb)
                       (key-binding-command kb)))

(define user-keymap
  (for/fold ([km default-layered-keymap])
            ([entry (in-list user-key-bindings)])
    (apply-key-binding km entry)))
