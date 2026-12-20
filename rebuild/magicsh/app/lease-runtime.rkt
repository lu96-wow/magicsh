#lang racket

;;; rebuild/magicsh/app/lease-runtime.rkt
;;;
;;; Foreground terminal-lease execution helpers used by the TUI capabilities.
;;; They wrap session command execution in release/acquire of the tty and
;;; translate the result/exception into the
;;; (session', status, [values,] exit-code, notices) shape expected by the host
;;; loop.
;;;
;;; Error routing: session stderr writes are tee'd to the terminal and captured
;;; per command.  Captured stderr lines and execution exceptions are returned
;;; as notice strings so the UI can surface them in the notices/error window;
;;; non-zero exit status alone is not treated as a notice (it remains $?).

(require "../tty/terminal.rkt"
         "../tty/lease.rkt"
         "../exec/effect.rkt"
         "../exec/io.rkt"
         "../os/signals.rkt"
         "../session.rkt")

(provide
 lease-run-command
 lease-run-sexp)

(define (exception-notice e)
  (format "magicsh: ~a" (exn-message e)))

(define (collect-notices exception-box read-err-lines)
  (define stderr-lines (read-err-lines))
  (if (unbox exception-box)
      (cons (unbox exception-box) stderr-lines)
      stderr-lines))

;; Run shell source in a foreground lease.  Returns
;;   (values session' status exit-code-or-#f notices)
(define (lease-run-command lease term sess source)
  (define-values (io* read-err-lines)
    (make-error-capturing-io (session-io sess)))
  (define exception-box (box #f))
  (define-values (sess* status exit-code)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (set-box! exception-box (exception-notice e))
            (values sess 1 #f))])
      (define-values (sess1 status1 exit-code1)
        (lease-run! lease
                    (λ ()
                      (define-values (s2 st fx)
                        (session-run-source sess source #:io io*))
                      (values s2 st (effects-shell-exit-code fx)))))
      (with-handlers ([exn? void]) (terminal-update-size! term))
      (values sess1 status1 exit-code1)))
  (define notices (collect-notices exception-box read-err-lines))
  (values sess* status exit-code notices))

;; Run s-expression source in a foreground lease.  Returns
;;   (values session' status values exit-code-or-#f notices)
(define (lease-run-sexp lease term sess source)
  (define-values (io* read-err-lines)
    (make-error-capturing-io (session-io sess)))
  (define exception-box (box #f))
  (define-values (sess* status vals exit-code)
    (with-handlers
        ([(λ (e) (shell-signaled? e)) (λ (e) (raise e))]
         [exn:fail?
          (λ (e)
            (set-box! exception-box (exception-notice e))
            (values sess 1 '() #f))])
      (define-values (sess1 status1 vals1 exit-code1)
        (lease-run! lease
                    (λ ()
                      (define-values (s2 st vs fx)
                        (session-eval-sexp sess source #:io io*))
                      (values s2 st vs (effects-shell-exit-code fx)))))
      (with-handlers ([exn? void]) (terminal-update-size! term))
      (values sess1 status1 vals1 exit-code1)))
  (define notices (collect-notices exception-box read-err-lines))
  (values sess* status vals exit-code notices))
