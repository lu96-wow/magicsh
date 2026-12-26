#lang racket

;;; magicsh/posix/options.rkt
;;;
;;; POSIX shell option state stored in runtime-env's shell-state.  These
;;; options are per-session execution state and are never snapshotted.

(require "../env/runtime.rkt")

(provide
 shell-option-names
 shell-option-known?
 shell-option-short-letter
 shell-option-name-from-letter
 shell-option-name-from-long
 shell-option-ref
 shell-option-enabled?
 runtime-env-with-shell-option
 shell-option-flags)

(define option-specs
  ;; (canonical-name short-letter long-aliases)
  '((allexport #\a (allexport))
    (errexit #\e (errexit))
    (nounset #\u (nounset))
    (noexec #\n (noexec))
    (noglob #\f (noglob))
    (noclobber #\C (noclobber))
    (xtrace #\x (xtrace))
    (monitor #\m (monitor))
    (pipefail #f (pipefail))))

(define (shell-option-names)
  (map car option-specs))

(define (shell-option-known? opt)
  (and (memq opt (shell-option-names)) #t))

(define (shell-option-short-letter opt)
  (define row (assq opt option-specs))
  (and row (cadr row)))

(define (shell-option-name-from-letter ch)
  (for/first ([row (in-list option-specs)]
              #:when (equal? (cadr row) ch))
    (car row)))

(define (shell-option-name-from-long name)
  (define sym (if (symbol? name) name (string->symbol name)))
  (and (shell-option-known? sym) sym))

(define (shell-option-ref rt opt)
  (define v (hash-ref (runtime-env-options rt) opt #f))
  (and v #t))

(define (shell-option-enabled? rt opt)
  (shell-option-ref rt opt))

(define (runtime-env-with-shell-option rt opt enabled?)
  (unless (shell-option-known? opt)
    (error 'runtime-env-with-shell-option "unknown shell option: ~s" opt))
  (define current (runtime-env-options rt))
  (define next
    (if enabled?
        (hash-set current opt #t)
        (hash-remove current opt)))
  (runtime-env-with-options rt next))

;; Return the short-option letters enabled, e.g. "eufC".  Long-only options
;; such as pipefail are omitted from $- as in bash/dash.
(define (shell-option-flags rt)
  (apply string
         (for/list ([row (in-list option-specs)]
                    #:when (and (cadr row)
                                (shell-option-enabled? rt (car row))))
           (cadr row))))
