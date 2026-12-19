#lang racket

;;; rebuild/magicsh/app/lease-runtime.rkt
;;;
;;; Foreground terminal-lease execution helpers used by the TUI capabilities.
;;; They wrap session command execution in release/acquire of the tty and
;;; translate the result/exception into the (session', status, [values,]
;;; exit-code) shape expected by the host loop.

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../exec/effect.rkt"
         "../exec/signals.rkt"
         "../session.rkt")

(provide
 lease-run-command
 lease-run-sexp)

;; Run shell source in a foreground lease.  Returns
;;   (values session' status exit-code-or-#f)
(define (lease-run-command lease term sess source)
  (with-handlers
      ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
       [exn:fail?
        (λ (e)
          (eprintf "magicsh: ~a\n" (exn-message e))
          (flush-output (current-error-port))
          (values sess 1 #f))])
    (define-values (sess* status exit-code)
      (lease-run! lease
                  (λ ()
                    (define-values (s2 st fx)
                      (session-run-source sess source))
                    (values s2 st (effects-shell-exit-code fx)))))
    (with-handlers ([exn? void]) (terminal-update-size! term))
    (values sess* status exit-code)))

;; Run s-expression source in a foreground lease.  Returns
;;   (values session' status values exit-code-or-#f)
(define (lease-run-sexp lease term sess source)
  (with-handlers
      ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
       [exn:fail?
        (λ (e)
          (eprintf "magicsh: ~a\n" (exn-message e))
          (flush-output (current-error-port))
          (values sess 1 '() #f))])
    (define-values (sess* status vals exit-code)
      (lease-run! lease
                  (λ ()
                    (define-values (s2 st vs fx)
                      (session-eval-sexp sess source))
                    (values s2 st vs (effects-shell-exit-code fx)))))
    (with-handlers ([exn? void]) (terminal-update-size! term))
    (values sess* status vals exit-code)))
