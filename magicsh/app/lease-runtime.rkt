#lang racket

;;; magicsh/app/lease-runtime.rkt
;;;
;;; Foreground terminal-lease execution helpers used by the TUI capabilities.
;;; They wrap session command execution in release/acquire of the tty and
;;; translate the result/exception into the
;;; (session', status, [values,] exit-code, notices) shape expected by the host
;;; loop.
;;;
;;; Error routing:
;;;   * shell/repl stderr is written directly to the foreground terminal as
;;;     normal shell output; it is never mirrored into the notices window.
;;;   * only uncaught execution exceptions (host/project failures) are turned
;;;     into notice lines and surfaced in the notices/error window.
;;;   * non-zero exit status alone is not a notice (it remains $?).

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../exec/effect.rkt"
         "../os/signals.rkt"
         "../session.rkt")

(provide
 lease-run-command
 lease-run-repl
 lease-run-trap
 run-command-with-runner
 run-repl-with-runner
 run-trap-with-runner)

(define (exception-notice e)
  (format "magicsh: ~a" (exn-message e)))

(define (notices-for-exception exception-message)
  (if exception-message (list exception-message) '()))

;; Run shell source with an injected lease/runner wrapper.
;;   run! : (thunk -> values) -- usually (λ (t) (lease-run! lease t))
;; Returns (values session' status exit-code-or-#f notices).
(define (run-command-with-runner run! term sess source)
  (define-values (sess* status exit-code exception-message)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (values sess 1 #f (exception-notice e)))])
      (define-values (sess1 status1 exit-code1)
        (run!
         (λ ()
           (define-values (s2 st fx)
             (session-run-source sess source))
           (values s2 st (effects-shell-exit-code fx)))))
      (when term
        (with-handlers ([exn? void]) (terminal-update-size! term)))
      (values sess1 status1 exit-code1 #f)))
  (values sess* status exit-code (notices-for-exception exception-message)))

;; Run s-expression source with an injected lease/runner wrapper.
;; Returns (values session' status values exit-code-or-#f notices).
(define (run-repl-with-runner run! term sess source)
  (define-values (sess* status vals exit-code exception-message)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (values sess 1 '() #f (exception-notice e)))])
      (define-values (sess1 status1 vals1 exit-code1)
        (run!
         (λ ()
           (define-values (s2 st vs fx)
             (session-eval-repl sess source))
           (values s2 st vs (effects-shell-exit-code fx)))))
      (when term
        (with-handlers ([exn? void]) (terminal-update-size! term)))
      (values sess1 status1 vals1 exit-code1 #f)))
  (values sess* status vals exit-code (notices-for-exception exception-message)))

;; Run a shell trap action in a foreground lease.  Unlike a normal command,
;; natural completion does not run the EXIT trap (an explicit `exit` inside the
;; action still does).
(define (run-trap-with-runner run! term sess source)
  (define-values (sess* status exit-code exception-message)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (values sess 1 #f (exception-notice e)))])
      (define-values (sess1 status1 exit-code1)
        (run!
         (λ ()
           (define-values (s2 st fx)
             (session-run-trap-action sess source))
           (values s2 st (effects-shell-exit-code fx)))))
      (when term
        (with-handlers ([exn? void]) (terminal-update-size! term)))
      (values sess1 status1 exit-code1 #f)))
  (values sess* status exit-code (notices-for-exception exception-message)))

;; Run shell source in a foreground lease.
(define (lease-run-command lease term sess source)
  (run-command-with-runner (λ (thunk) (lease-run! lease thunk))
                           term sess source))

;; Run s-expression source in a foreground lease.
(define (lease-run-repl lease term sess source)
  (run-repl-with-runner (λ (thunk) (lease-run! lease thunk))
                        term sess source))

;; Run a trap action in a foreground lease.
(define (lease-run-trap lease term sess source)
  (run-trap-with-runner (λ (thunk) (lease-run! lease thunk))
                        term sess source))
