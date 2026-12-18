#lang racket

;;; rebuild/magicsh/ui/display-event.rkt - pure surface input events

(require "../editor/keymap.rkt")

(provide
 (struct-out key-press)
 (struct-out text-input)
 (struct-out resize-event)
 (struct-out notice-event)
 (struct-out submit-event)
 (struct-out cancel-event)
 (struct-out toggle-mode-event)
 (struct-out command-finished-event)
 (struct-out cursor-result-event)
 (struct-out custom-event)
 key-press/spec)

;; key/mods use the same representation as editor/keymap.rkt
(struct key-press (key mods) #:transparent)
(struct text-input (text) #:transparent)
(struct resize-event (rows cols) #:transparent)
(struct notice-event (lines) #:transparent)
(struct submit-event () #:transparent)
(struct cancel-event () #:transparent)
(struct toggle-mode-event () #:transparent)
(struct command-finished-event (status) #:transparent)
(struct cursor-result-event (ok? row col) #:transparent)
(struct custom-event (name payload) #:transparent)

(define (key-press/spec spec)
  (define-values (key mods) (parse-key-spec spec))
  (key-press key mods))
