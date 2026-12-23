#lang racket

;;; magicsh/app/snapshot-ops.rkt
;;;
;;; Session-level snapshot file IO used by the TUI capability bundle.  Config
;;; snapshots only replace session config-env; runtime cwd/env are untouched.
;;; Failures are reported as returned notice strings rather than exceptions so
;;; UI actions can stay on their normal state path.

(require racket/path
         "../env/config.rkt"
         "../env/snapshot.rkt"
         "../session.rkt")

(provide
 save-session-snapshot!
 load-session-snapshot!)

(define (normalize-snapshot-path path)
  (unless (or (string? path) (path? path))
    (error 'snapshot-path "expected file path, got: ~s" path))
  (expand-user-path path))

(define (save-session-snapshot! sess path)
  (with-handlers
      ([exn? (λ (e)
               (values sess
                       (format "snapshot save failed: ~a"
                               (exn-message e))))])
    (define path* (normalize-snapshot-path path))
    (define snap (config-env-snapshot (session-config-env sess)))
    (with-output-to-file path*
      (λ ()
        (write (config-snapshot->sexpr snap))
        (newline))
      #:exists 'truncate/replace)
    (values sess (format "saved config snapshot: ~a" path*))))

(define (load-session-snapshot! sess path)
  (with-handlers
      ([exn? (λ (e)
               (values sess
                       (format "snapshot load failed: ~a"
                               (exn-message e))))])
    (define path* (normalize-snapshot-path path))
    (define sx (call-with-input-file path* read))
    (define snap (sexpr->config-snapshot sx))
    (define cfg* (config-env-from-snapshot snap))
    (values (struct-copy session sess [config-env cfg*])
            (format "loaded config snapshot: ~a" path*))))
