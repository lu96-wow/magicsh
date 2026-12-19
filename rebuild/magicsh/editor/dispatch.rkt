#lang racket

;;; rebuild/magicsh/editor/dispatch.rkt - editor event dispatch and command result normalization

(require (only-in tui
                  mods-ctrl? mods-alt?
                  key-event? key-event-key key-event-mods
                  paste-event? paste-event-bytes paste-event-text
                  resize-event? resize-event-rows resize-event-cols
                  mouse-event? null-event? other-event?)
         "command.rkt"
         "keymap.rkt"
         "state.rkt"
         "edit.rkt")

(provide editor-run-command editor-dispatch-event)

(define (normalize-command-result st r)
  (cond
    [(transition? r) r]
    [(editor-state? r) (outcome-transition r 'handled)]
    [(symbol? r) (outcome-transition st r)]
    [else (error 'editor-run-command "invalid command result: ~a" r)]))

(define (editor-run-command st cmd arg)
  (unless (command? cmd)
    (error 'editor-run-command "expected a command: ~a" cmd))
  (normalize-command-result st ((command-handler cmd) st arg)))

;; input-mode-or-layers selects the keymap layer chain, e.g. 'shell ->
;; (shell editor global), 'sexp -> (sexp editor global), or an explicit layer
;; list.  #f skips mode-specific layers and uses (editor global).
(define (input-mode-symbol mode-or-layers)
  (cond
    [(memq mode-or-layers '(shell sexp)) mode-or-layers]
    [(list? mode-or-layers)
     (for/first ([m (in-list mode-or-layers)]
                 #:when (memq m '(shell sexp)))
       m)]
    [else #f]))

(define (editor-dispatch-event st ev [input-mode-or-layers #f])
  (cond
    [(key-event? ev)
     (define mods (key-event-mods ev))
     (define raw-key (key-event-key ev))
     (define key (normalize-key raw-key mods))
     (define mode-sym (input-mode-symbol input-mode-or-layers))
     (define cmd (keymap-lookup (editor-state-keymap st)
                                key mods input-mode-or-layers))
     (parameterize ([current-input-mode mode-sym])
       (cond
         [cmd (editor-run-command st cmd ev)]
         [(and (char? key)
               (not (mods-ctrl? mods))
               (not (mods-alt? mods)))
          (outcome-transition (editor-insert-typed st (string key) mode-sym) 'handled)]
         [else (outcome-transition st 'unhandled)]))]
    [(paste-event? ev)
     (define bytes (paste-event-bytes ev))
     (define text (paste-event-text ev))
     (define h (editor-hook st 'on-paste))
     (if h
         (let ([res (h st bytes text)])
           (cond
             [(eq? res 'ignore) (outcome-transition st 'handled)]
             [(string? res)
              (outcome-transition (editor-insert st res) 'handled)]
             [else
              (outcome-transition (editor-insert st text) 'handled)]))
         (outcome-transition (editor-insert st text) 'handled))]
    [(resize-event? ev)
     (invoke-hook st 'on-resize
                  (list (resize-event-rows ev) (resize-event-cols ev)))
     (outcome-transition st 'resize)]
    [(mouse-event? ev) (outcome-transition st 'unhandled)]
    [(null-event? ev) (outcome-transition st 'handled)]
    [(other-event? ev) (outcome-transition st 'unhandled)]
    [else (outcome-transition st 'unhandled)]))
