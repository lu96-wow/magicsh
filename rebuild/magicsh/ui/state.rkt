#lang racket

;;; rebuild/magicsh/ui/state.rkt
;;;
;;; Core immutable UI state and pure state operations that do not need host
;;; capabilities.  The live input view owns the editor document, selection,
;;; prompt, input mode and workspace geometry; ui-state adds REPL-level UI
;;; registers (notices, panels, theme).

(require "../editor/model.rkt"
         "../editor/state.rkt"
         "../editor/commands.rkt"
         "input-view.rkt"
         "styled.rkt")

(provide
 (struct-out ui-state)
 make-ui-state
 ui-state-input
 ui-state-notices
 ui-state-show-help?
 ui-state-config-diff
 ui-state-running?
 ui-state-theme
 ui-state-set-input
 ui-state-set-notices
 ui-state-set-show-help
 ui-state-set-config-diff
 ui-state-set-running
 ui-state-set-theme
 ui-state-clear-notices
 ui-state-open-help
 ui-state-open-config-diff
 ui-state-close-panels
 ui-state-resize
 ui-state-set-input-view-text
 ui-state-set-mode
 ui-state-reset-input
 ui-state-toggle-mode)

(struct ui-state
  (input                 ; input-view: editor + prompt + geometry + mode
   notices               ; listof string
   show-help?            ; boolean
   config-diff           ; #f | config-diff
   running?              ; boolean
   theme)                ; hash role -> face/token
  #:transparent)

(define (make-ui-state input
                       [notices '()]
                       [show-help? #f]
                       [config-diff #f]
                       [running? #f]
                       [theme (hash)])
  (unless (input-view? input)
    (error 'make-ui-state "expected input-view, got: ~s" input))
  (ui-state input notices (and show-help? #t) config-diff
            (and running? #t) theme))

(define (ui-state-set-input st v) (struct-copy ui-state st [input v]))
(define (ui-state-set-notices st v) (struct-copy ui-state st [notices v]))
(define (ui-state-set-show-help st v)
  (struct-copy ui-state st [show-help? (and v #t)]))
(define (ui-state-set-config-diff st v) (struct-copy ui-state st [config-diff v]))
(define (ui-state-set-running st v)
  (struct-copy ui-state st [running? (and v #t)]))
(define (ui-state-set-theme st v) (struct-copy ui-state st [theme v]))

;; ── pure REPL UI registers ────────────────────────────────────────────

(define (ui-state-clear-notices st)
  (ui-state-set-notices st '()))

(define (ui-state-open-help st)
  (ui-state-set-show-help (ui-state-set-config-diff st #f) #t))

(define (ui-state-open-config-diff st diff)
  (ui-state-set-show-help (ui-state-set-config-diff st diff) #f))

(define (ui-state-close-panels st)
  (ui-state-set-show-help (ui-state-set-config-diff st #f) #f))

(define (ui-state-resize st rows cols)
  (ui-state-set-input st (input-view-resize (ui-state-input st) rows cols)))

(define (ui-state-set-input-view-text st text)
  (ui-state-set-input st (input-view-set-text (ui-state-input st) text)))

(define (ui-state-set-mode st mode locked?)
  (ui-state-set-input st (input-view-set-mode (ui-state-input st) mode locked?)))

(define (ui-state-reset-input st)
  (ui-state-set-input st (input-view-reset (ui-state-input st))))

;; Ctrl+T / :mode semantics: shell -> locked sexp; any sexp -> shell.
(define (ui-state-toggle-mode st)
  (define iv (ui-state-input st))
  (if (eq? (input-view-mode iv) 'sexp)
      (ui-state-set-input st (input-view-set-mode iv 'shell #f))
      (ui-state-set-input st (input-view-set-mode iv 'sexp #t))))
