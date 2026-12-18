#lang racket

;;; magicsh - pure REPL state machine and explicit effect descriptions
;;;
;;; Responsibility: decide what happens for each input/synthetic event without
;;; touching the terminal or spawning processes.  State is immutable
;;; repl-state; results are (values new-state effects).  The outer runner in
;;; app/effects.rkt interprets effects (write ops via render/sink, flush, query
;;; cursor via tty/lease, run shell command, run s-exp evaluator, exit) and
;;; feeds synthetic events back:
;;;   command-finished-event : shell command/s-exp returned or raised shell-exit
;;;   cursor-result-event    : answer to DSR cursor query
;;;
;;; Input mode model (stored in the buoy as mode + locked? flag):
;;;   * shell: edit-driven auto mode; first non-whitespace '(' promotes to sexp
;;;   * sexp + locked? #f (auto): reverts to shell when text no longer starts '('
;;;   * sexp + locked? #t: set explicitly with Ctrl+T; only Ctrl+T leaves it
;;; Ctrl+T always toggles: shell -> locked sexp, any sexp -> shell.
;;; Toggling itself never triggers auto-promotion/demotion; auto derivation runs
;;; only after text content changes or input resets (submit/cancel/reclaim).

(require racket/string
         "../shell/syntax/ast.rkt"
         "../shell/syntax/parser.rkt"
         "../ui/buoy/state.rkt"
         "../ui/buoy/plans.rkt"
         "../ui/buoy/event.rkt"
         "../ui/prompt.rkt"
         "../editor/model.rkt"
         "../editor/state.rkt"
         "../editor/command.rkt"
         "../editor/edit.rkt"
         "../editor/commands.rkt"
         "../editor/sexp-scan.rkt"
         "effects.rkt")

(provide
 ;; state
 (struct-out repl-state)
 make-repl-state repl-workspace
 current-prompt-config
 ;; transitions
 repl-start
 repl-handle-event
 incomplete-source?)

;; ── state ─────────────────────────────────────────────────────────────

(struct repl-state (buoy mode exit-code shell-prompt) #:transparent)

(define (make-repl-state rows cols row col
                         #:prompt [prompt #f]
                         #:reserve [reserve 0]
                         #:editor [editor (default-editor)])
  (define shell-prompt
    (or prompt (prompt-config-shell-prompt (current-prompt-config))))
  (repl-state (make-buoy rows cols row col shell-prompt reserve editor)
              'editing
              #f
              shell-prompt))

(define (repl-workspace st)
  (buoy-workspace (repl-state-buoy st)))

;; ── helpers ───────────────────────────────────────────────────────────

(define (incomplete-source? src)
  (with-handlers ([shell-incomplete? (λ (e) #t)]
                  [exn? (λ (e) #f)])
    (parse-shell src)
    #f))

(define (write-render-effects ops)
  (list (write-ops-effect ops) (flush-effect)))

;; Keep buoy prompt consistent with derived input mode.  Must be called after
;; any editor change and before computing render/commit plans.
(define (sync-prompt st b)
  (define mode (buoy-input-mode b))
  (define cfg (current-prompt-config))
  (buoy-set-prompt b
                   (if (eq? mode 'sexp)
                       (prompt-config-sexp-prompt cfg)
                       (repl-state-shell-prompt st))))

;; Automatic mode derivation for unlocked input.  Locked s-exp mode ignores
;;; buffer content; auto s-exp mode follows the leading '(' rule.
(define (auto-input-mode b)
  (cond
    [(buoy-input-mode-locked? b) b]
    [else
     (define desired (input-mode-of-text (editor-text (buoy-editor b))))
     (if (eq? desired (buoy-input-mode b))
         b
         (buoy-set-input-mode b desired #f))]))

(define (state-with-buoy st b mode)
  (repl-state b mode (repl-state-exit-code st) (repl-state-shell-prompt st)))

(define (sexp-editor-ready? ed)
  (define src (editor-text ed))
  (define scan (scan-sexp-text src))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (and (sexp-scan-complete? scan)
       (selection-empty? sel)
       (cursor-at-document-end? src
                                (cons (point-line p) (point-column p)))))

;; ── initial render ────────────────────────────────────────────────────

(define (repl-start st)
  (define b (sync-prompt st (auto-input-mode (repl-state-buoy st))))
  (define-values (ops b*) (buoy-render-plan b))
  (values (state-with-buoy st b* 'editing)
          (write-render-effects ops)))

;; ── event transition ──────────────────────────────────────────────────

(define (repl-handle-event st ev)
  (define b (repl-state-buoy st))
  (cond
    ;; Asynchronous job status lines: print above live input, then redraw it.
    [(job-notice-event? ev)
     (define-values (notice-ops b1)
       (buoy-notice-plan b (job-notice-event-lines ev)))
     (define b1* (sync-prompt st b1))
     (define-values (render-ops b2) (buoy-render-plan b1*))
     (values (state-with-buoy st b2 'editing)
             (write-render-effects (append notice-ops render-ops)))]

    ;; DSR cursor result after a foreground command: reclaim prompt position.
    [(cursor-result-event? ev)
     (define-values (reclaim-ops b1)
       (buoy-reclaim-plan b (cursor-result-event-row ev)
                          (cursor-result-event-col ev)))
     (define b2 (sync-prompt st (auto-input-mode (buoy-reset-input b1))))
     (define-values (render-ops b3) (buoy-render-plan b2))
     (values (state-with-buoy st b3 'editing)
             (write-render-effects (append reclaim-ops render-ops)))]

    ;; Foreground command finished: exit, or ask terminal for real cursor.
    [(command-finished-event? ev)
     (define code (command-finished-event-exit-code ev))
     (if (eq? code #f)
         (values (state-with-buoy st b 'reclaiming)
                 (list (query-cursor-effect)))
         (values (repl-state b 'exiting code (repl-state-shell-prompt st))
                 (list (exit-effect code))))]

    [else
     (define old-text (editor-text (buoy-editor b)))
     (define-values (b0 tr) (buoy-dispatch-event b ev))
     (define outcome (transition-outcome tr))
     (define base-effects (transition-effects tr))
     (define new-text (editor-text (buoy-editor b0)))
     ;; Auto mode follows content edits, except the explicit toggle event itself
     ;; (otherwise toggling locked s-exp -> shell with a leading '(' in the
     ;; buffer would immediately bounce back).
     (define b0*
       (if (and (not (string=? old-text new-text))
                (not (eq? outcome 'toggle-input-mode)))
           (auto-input-mode b0)
           b0))
     (define b1 (sync-prompt st b0*))
     (cond
       [(eq? outcome 'resize)
        (define-values (ops b2) (buoy-render-plan b1))
        (values (state-with-buoy st b2 'editing)
                (append base-effects (write-render-effects ops)))]

       [(eq? outcome 'submit)
        (define ed1 (buoy-editor b1))
        (define src (editor-text ed1))
        (define mode (buoy-input-mode b1))
        (cond
          [(eq? mode 'sexp)
           (cond
             [(and (string=? (string-trim src) "")
                   (not (string=? src "")))
              ;; whitespace-only line (e.g. Tab indentation): keep editing and
              ;; insert an indented newline instead of evaluating whitespace.
              (define b2 (sync-prompt st
                                      (auto-input-mode
                                       (buoy-set-editor b1
                                                        (editor-insert-newline ed1 mode)))))
              (define-values (ops b3) (buoy-render-plan b2))
              (values (state-with-buoy st b3 'editing)
                      (append base-effects (write-render-effects ops)))]
             [(sexp-editor-ready? ed1)
              ;; balanced + cursor at end: finish input and evaluate s-exp
              (define-values (commit-ops b2) (buoy-commit-plan b1))
              (values (state-with-buoy st b2 'running)
                      (append base-effects
                              (list (write-ops-effect commit-ops)
                                    (flush-effect)
                                    (run-sexp-effect src))))]
             [else
              ;; otherwise Enter edits: insert indented newline at cursor/selection
              (define b2 (sync-prompt st
                                      (auto-input-mode
                                       (buoy-set-editor b1
                                                        (editor-insert-newline ed1 mode)))))
              (define-values (ops b3) (buoy-render-plan b2))
              (values (state-with-buoy st b3 'editing)
                      (append base-effects (write-render-effects ops)))])]
          [else
           (cond
             [(incomplete-source? src)
              ;; continuation line: keep editing with current line indentation
              (define b2 (sync-prompt st
                                      (auto-input-mode
                                       (buoy-set-editor b1
                                                        (editor-insert-newline ed1 mode)))))
              (define-values (ops b3) (buoy-render-plan b2))
              (values (state-with-buoy st b3 'editing)
                      (append base-effects (write-render-effects ops)))]
             [(string=? src "")
              ;; truly empty submit: commit blank line then reset prompt
              (define-values (commit-ops b2) (buoy-commit-plan b1))
              (define b3 (sync-prompt st
                                      (auto-input-mode (buoy-reset-input b2))))
              (define-values (ops b4) (buoy-render-plan b3))
              (values (state-with-buoy st b4 'editing)
                      (append base-effects
                              (write-render-effects
                               (append commit-ops ops))))]
             [(string=? (string-trim src) "")
              ;; whitespace-only line (e.g. Tab indentation): keep editing and
              ;; insert an indented newline instead of discarding the indent.
              (define b2 (sync-prompt st
                                      (auto-input-mode
                                       (buoy-set-editor b1
                                                        (editor-insert-newline ed1 mode)))))
              (define-values (ops b3) (buoy-render-plan b2))
              (values (state-with-buoy st b3 'editing)
                      (append base-effects (write-render-effects ops)))]
             [else
              (define-values (commit-ops b2) (buoy-commit-plan b1))
              ;; committed input stays on screen; runner executes in cooked mode
              (values (state-with-buoy st b2 'running)
                      (append base-effects
                              (list (write-ops-effect commit-ops)
                                    (flush-effect)
                                    (run-command-effect src))))])])]

       [(eq? outcome 'toggle-input-mode)
        ;; Ctrl+T: shell -> locked sexp; any sexp -> shell (unlocked).
        (define b1*
          (if (eq? (buoy-input-mode b1) 'sexp)
              (buoy-set-input-mode b1 'shell #f)
              (buoy-set-input-mode b1 'sexp #t)))
        (define b2 (sync-prompt st b1*))
        (define-values (ops b3) (buoy-render-plan b2))
        (values (state-with-buoy st b3 'editing)
                (append base-effects (write-render-effects ops)))]

       [(eq? outcome 'cancel)
        (define b2 (sync-prompt st (auto-input-mode (buoy-reset-input b1))))
        (define-values (ops b3) (buoy-render-plan b2))
        (values (state-with-buoy st b3 'editing)
                (append base-effects (write-render-effects ops)))]

       [else
        (define-values (ops b2) (buoy-render-plan b1))
        (values (state-with-buoy st b2 'editing)
                (append base-effects (write-render-effects ops)))])]))
