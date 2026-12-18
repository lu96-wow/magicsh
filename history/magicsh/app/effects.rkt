#lang racket

;;; magicsh - effect interpreter for the pure REPL state machine

(require racket/port
         "../repl/state.rkt"
         "../repl/effects.rkt"
         "../ui/buoy/state.rkt"
         "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../render/sink.rkt"
         "../shell/exec/adapter.rkt"
         "../shell/control.rkt"
         "../shell/signals.rkt"
         "../shell/sexp/evaluator.rkt")

(provide state-resize-if-needed interpret-effects)

;; After a foreground command returns, the terminal may have been resized
;; while the child owned the foreground process group (SIGWINCH went to the
;; child, not the shell).  Refresh the buoy dimensions before reclaiming.
(define (state-resize-if-needed state term)
  (terminal-update-size! term)
  (define rows (terminal-rows term))
  (define cols (terminal-cols term))
  (define b (repl-state-buoy state))
  (if (and (= (buoy-rows b) rows) (= (buoy-cols b) cols))
      state
      (repl-state (buoy-resize b rows cols)
                  (repl-state-mode state)
                  (repl-state-exit-code state)
                  (repl-state-shell-prompt state))))

(define (interpret-effects state effects lease term sexp-eval)
  (let loop ([state state] [pending effects])
    (cond
      [(null? pending) (values state #f)]
      [else
       (define eff (car pending))
       (define rest (cdr pending))
       (cond
         [(write-ops-effect? eff)
          (write-ops! (write-ops-effect-ops eff) (current-output-port))
          (loop state rest)]
         [(flush-effect? eff)
          (flush-output (current-output-port))
          (loop state rest)]
         [(exit-effect? eff)
          (values state (exit-effect-code eff))]
         [(run-command-effect? eff)
          (let ()
            (define exit-code #f)
            (with-handlers
                ([shell-exit?
                  (λ (e) (set! exit-code (shell-exit-code e)))]
                 [shell-interrupted?
                  (λ (e)
                    ;; A canceled in-process command is a normal command
                    ;; completion with status 128+sig, not a shell `exit`.
                    (current-shell-status
                     (+ 128 (shell-interrupted-signal e))))]
                 ;; Fallback only: the shell blocks SIGINT/SIGQUIT/HUP/TERM,
                 ;; so Racket's signal->break path should never fire here.
                 [exn:break?
                  (λ (e)
                    (current-shell-status 130))])
              (lease-run! lease
                (λ ()
                  (shell-execute-source!
                   (run-command-effect-source eff)))))
            (define state1 (state-resize-if-needed state term))
            (define-values (st2 fx2)
              (repl-handle-event state1 (command-finished-event exit-code)))
            (loop st2 (append fx2 rest)))]
         [(run-sexp-effect? eff)
          (let ()
            (define exit-code #f)
            (define result-status (current-shell-status))
            (with-handlers
                ([shell-exit?
                  (λ (e) (set! exit-code (shell-exit-code e)))]
                 [shell-interrupted?
                  (λ (e)
                    (define code (+ 128 (shell-interrupted-signal e)))
                    (set! result-status code)
                    (current-shell-status code))]
                 [exn:break?
                  (λ (e)
                    (set! result-status 130)
                    (current-shell-status 130))])
              (lease-run! lease
                (λ ()
                  (set! result-status
                        (sexp-evaluator-eval!
                         sexp-eval
                         (run-sexp-effect-source eff)
                         #:in (current-input-port)
                         #:out (current-output-port)
                         #:err (current-error-port)
                         #:status (current-shell-status))))))
            (unless exit-code
              (current-shell-status result-status))
            (define state1 (state-resize-if-needed state term))
            (define-values (st2 fx2)
              (repl-handle-event state1 (command-finished-event exit-code)))
            (loop st2 (append fx2 rest)))]
         [(query-cursor-effect? eff)
          (define-values (ok row col) (lease-query-cursor! lease))
          (define-values (st2 fx2)
            (repl-handle-event state (cursor-result-event ok row col)))
          (loop st2 (append fx2 rest))]
         [else
          (error 'main "unknown effect: ~a" eff)])])))
