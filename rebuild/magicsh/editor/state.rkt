#lang racket

;;; rebuild/magicsh/editor/state.rkt - immutable editor state, hooks, and state transitions

(require racket/list
         "model.rkt"
         "keymap.rkt"
         "command.rkt")

(provide
 editor? editor-state?
 (struct-out editor-state)
 editor-document editor-text editor-selections editor-primary
 editor-revision editor-context editor-keymap editor-hooks
 editor-set-document editor-set-text editor-set-selections
 editor-set-context editor-set-keymap
 editor-bind-key editor-unbind-key
 editor-hook editor-set-hook editor-remove-hook
 editor-reset-empty
 document-end-point
 clamp-ss-to-doc
 invoke-hook
 current-input-mode)

(struct editor-state
  (document selections keymap hooks context)
  #:transparent)

(define editor? editor-state?)

;; Dynamic mode binding used while dispatching a key through a layered keymap;
;; commands (e.g. insert-newline) can query which input mode was active.
(define current-input-mode (make-parameter #f))

(define (editor-document st) (editor-state-document st))
(define (editor-text st) (document->string (editor-state-document st)))
(define (editor-selections st) (editor-state-selections st))
(define (editor-primary st)
  (selections-primary (editor-state-selections st)))
(define (editor-revision st)
  (document-revision (editor-state-document st)))
(define (editor-context st) (editor-state-context st))
(define (editor-keymap st) (editor-state-keymap st))
(define (editor-hooks st) (editor-state-hooks st))

(define (clamp-ss-to-doc doc ss)
  (selections-clamp ss
                    (document-line-count doc)
                    (λ (i) (document-line-length doc i))))

(define (editor-set-document st doc)
  (editor-state doc
                (clamp-ss-to-doc doc (editor-state-selections st))
                (editor-state-keymap st)
                (editor-state-hooks st)
                (editor-state-context st)))

(define (editor-set-selections st ss)
  (editor-state (editor-state-document st)
                (clamp-ss-to-doc (editor-state-document st) ss)
                (editor-state-keymap st)
                (editor-state-hooks st)
                (editor-state-context st)))

(define (document-end-point doc)
  (define n (document-line-count doc))
  (make-point (sub1 n) (document-line-length doc (sub1 n))))

(define (editor-set-text st s)
  (define doc (document-open s))
  (editor-state doc
                (selections-one (caret (document-end-point doc)))
                (editor-state-keymap st)
                (editor-state-hooks st)
                (editor-state-context st)))

(define (editor-set-context st v)
  (editor-state (editor-state-document st)
                (editor-state-selections st)
                (editor-state-keymap st)
                (editor-state-hooks st)
                v))

(define (editor-set-keymap st km)
  (editor-state (editor-state-document st)
                (editor-state-selections st)
                km
                (editor-state-hooks st)
                (editor-state-context st)))

(define (editor-reset-empty st)
  (editor-set-text st ""))

;; Bind/unbind in a layered keymap.  Default layer is 'editor (common to all
;; input modes); pass 'shell / 'repl / 'global for mode-specific overrides.
;; A flat keymap keeps its historical single-table behavior.
(define (editor-bind-key st key mods cmd [layer 'editor])
  (define km (editor-state-keymap st))
  (editor-set-keymap
   st
   (cond
     [(layered-keymap? km) (layered-keymap-bind km layer key mods cmd)]
     [else (keymap-bind km key mods cmd)])))

(define (editor-unbind-key st key mods [layer 'editor])
  (define km (editor-state-keymap st))
  (editor-set-keymap
   st
   (cond
     [(layered-keymap? km) (layered-keymap-unbind km layer key mods)]
     [else (keymap-unbind km key mods)])))

;; ── declarative hooks ─────────────────────────────────────────────────

(define valid-hook-names '(on-change on-submit on-cancel on-resize on-paste))

(define (editor-hook st name)
  (hash-ref (editor-state-hooks st) name #f))

(define (editor-set-hook st name proc)
  (unless (memq name valid-hook-names)
    (error 'editor-set-hook "unknown hook: ~a" name))
  (when proc
    (unless (procedure? proc)
      (error 'editor-set-hook "hook must be procedure or #f")))
  (define hooks (editor-state-hooks st))
  (editor-state (editor-state-document st)
                (editor-state-selections st)
                (editor-state-keymap st)
                (if proc
                    (hash-set hooks name proc)
                    (hash-remove hooks name))
                (editor-state-context st)))

(define (editor-remove-hook st name)
  (editor-set-hook st name #f))

(define (invoke-hook st name args)
  (define h (editor-hook st name))
  (and h (apply h (cons st args))))

;; ── multi-selection editing engine ────────────────────────────────────
