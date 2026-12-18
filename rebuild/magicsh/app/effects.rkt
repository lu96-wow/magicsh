#lang racket

;;; rebuild/magicsh/app/effects.rkt
;;;
;;; Host-side interpreter for pure display effects.  The TUI loop supplies
;;; callbacks for terminal writes, cursor queries, and shell/s-exp execution;
;;; tests can supply headless callbacks.

(require racket/list
         racket/file
         racket/pretty
         "../env/snapshot.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/racket-context.rkt"
         "../ui/display-effect.rkt"
         "../ui/display-event.rkt"
         "../ui/surface.rkt"
         "../session.rkt")

(provide
 (struct-out ui-runtime)
 make-ui-runtime
 session-surface-ctx
 interpret-ui-effects
 apply-ui-event)

(struct ui-runtime
  (run-command   ; (session, source, mode) -> (values session' status)
   run-sexp      ; (session, source) -> (values session' status values)
   write-ops     ; (ops) -> void
   flush         ; () -> void
   query-cursor) ; () -> (values ok? row col)
  #:transparent)

(define (make-ui-runtime #:run-command run-command
                         #:run-sexp run-sexp
                         #:write-ops write-ops
                         #:flush flush
                         #:query-cursor query-cursor)
  (ui-runtime run-command run-sexp write-ops flush query-cursor))

(define (session-surface-ctx sess)
  (make-surface-ctx (session-config-env sess)
                    (session-runtime-env sess)
                    (session-racket-context sess)
                    (session-display-profile sess)))

;; Interpret a sequence of display effects.  Returns
;;   (values state' session' exit-code-or-#f wrote-ops?)
(define (interpret-ui-effects runtime surface state sess effects)
  (let loop ([state state]
             [sess sess]
             [pending effects]
             [wrote? #f]
             [exit #f])
    (cond
      [exit (values state sess exit wrote?)]
      [(null? pending) (values state sess #f wrote?)]
      [else
       (define eff (car pending))
       (define rest (cdr pending))
       (cond
         [(write-ops-effect? eff)
          ((ui-runtime-write-ops runtime) (write-ops-effect-ops eff))
          (loop state sess rest #t #f)]
         [(flush-effect? eff)
          ((ui-runtime-flush runtime))
          (loop state sess rest wrote? #f)]
         [(query-cursor-effect? eff)
          (define-values (ok? row col) ((ui-runtime-query-cursor runtime)))
          (define ctx (session-surface-ctx sess))
          (define-values (state* fx*)
            ((surface-update surface) state (cursor-result-event ok? row col) ctx))
          (loop state* sess (append fx* rest) wrote? #f)]
         [(run-command-effect? eff)
          (define-values (sess* status)
            ((ui-runtime-run-command runtime)
             sess
             (run-command-effect-source eff)
             (run-command-effect-mode eff)))
          (define ctx (session-surface-ctx sess*))
          (define-values (state* fx*)
            ((surface-update surface) state (command-finished-event status) ctx))
          (loop state* sess* (append fx* rest) wrote? #f)]
         [(run-sexp-effect? eff)
          (define-values (sess* status values)
            ((ui-runtime-run-sexp runtime) sess (run-sexp-effect-source eff)))
          (for ([v (in-list values)] #:unless (void? v))
            (pretty-print v))
          (define ctx (session-surface-ctx sess*))
          (define-values (state* fx*)
            ((surface-update surface) state (command-finished-event status) ctx))
          (loop state* sess* (append fx* rest) wrote? #f)]
         [(exit-effect? eff)
          (loop state sess '() wrote? (exit-effect-code eff))]
         [(notice-effect? eff)
          (define ctx (session-surface-ctx sess))
          (define-values (state* fx*)
            ((surface-update surface) state (notice-event (notice-effect-lines eff)) ctx))
          (loop state* sess (append fx* rest) wrote? #f)]
         [(save-config-snapshot-effect? eff)
          (define path (save-config-snapshot-effect-path eff))
          (define snap (config-env-snapshot (session-config-env sess)))
          (with-output-to-file path
            (λ ()
              (write (config-snapshot->sexpr snap))
              (newline)))
          (define notice
            (notice-effect (list (format "saved config snapshot: ~a" path))))
          (loop state sess (cons notice rest) wrote? #f)]
         [(load-config-snapshot-effect? eff)
          (define path (load-config-snapshot-effect-path eff))
          (define sx (call-with-input-file path read))
          (define snap (sexpr->config-snapshot sx))
          (define cfg* (config-env-from-snapshot snap))
          (define sess* (struct-copy session sess [config-env cfg*]))
          (define notice
            (notice-effect (list (format "loaded config snapshot: ~a" path))))
          (loop state sess* (cons notice rest) wrote? #f)]
         [(set-display-profile-effect? eff)
          (define profile* (set-display-profile-effect-profile eff))
          (define sess* (struct-copy session sess [display-profile profile*]))
          (define notice (notice-effect (list "display profile updated")))
          (loop state sess* (cons notice rest) wrote? #f)]
         [else
          (loop state sess rest wrote? #f)])])))

;; Convenience: feed one event into a surface and interpret resulting effects.
(define (apply-ui-event runtime surface state sess ev)
  (define ctx (session-surface-ctx sess))
  (define-values (state* fx) ((surface-update surface) state ev ctx))
  (interpret-ui-effects runtime surface state* sess fx))
