#lang racket

;;; rebuild/magicsh/exec/trace.rkt
;;;
;;; POSIX xtrace (`set -x`) output helpers.  Tracing happens after expansion
;;; and before a stage runs; output goes to the current shell's stderr using
;;; PS4 (default "+ ").

(require racket/list
         racket/string
         "../env/effective.rkt"
         "../posix/options.rkt"
         "context.rkt"
         "io.rkt")

(provide maybe-trace-command)

(define (trace-word s)
  (cond
    [(string=? s "") "''"]
    [(regexp-match? #px"^[A-Za-z0-9_./:=+,@%-]+$" s) s]
    [else (string-append "'" (string-replace s "'" "'\\''") "'")]))

(define (maybe-trace-command ctx items assignments)
  (define rt (sh-ctx-runtime ctx))
  (when (shell-option-enabled? rt 'xtrace)
    (define parts
      (append
       (for/list ([a (in-list assignments)])
         (format "~a=~a" (car a) (trace-word (cdr a))))
       (map trace-word items)))
    (unless (null? parts)
      (define cfg (sh-ctx-config ctx))
      (define ps4 (or (shell-var-value cfg rt "PS4") "+ "))
      (define io (sh-ctx-io ctx))
      (io-write-err io (string-append ps4 (string-join parts " ") "\n"))
      (io-flush io))))
