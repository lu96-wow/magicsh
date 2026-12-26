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
    (pipefail #f (pipefail))
    ;; Extension: warn when a shell operation overrides an existing name.
    ;; Default-on; `set +o warn-overrides` disables it explicitly.
    (warn-overrides #f (warn-overrides))))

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

(define (shell-option-default-enabled? opt)
  (eq? opt 'warn-overrides))

(define (shell-option-ref rt opt)
  (define options (runtime-env-options rt))
  (cond
    [(hash-has-key? options opt) (and (hash-ref options opt) #t)]
    [else (shell-option-default-enabled? opt)]))

(define (shell-option-enabled? rt opt)
  (shell-option-ref rt opt))

(define (runtime-env-with-shell-option rt opt enabled?)
  (unless (shell-option-known? opt)
    (error 'runtime-env-with-shell-option "unknown shell option: ~s" opt))
  (define current (runtime-env-options rt))
  (define next
    (cond
      [(shell-option-default-enabled? opt)
       (hash-set current opt (and enabled? #t))]
      [enabled? (hash-set current opt #t)]
      [else (hash-remove current opt)]))
  (runtime-env-with-options rt next))

;; Return the short-option letters enabled, e.g. "eufC".  Long-only options
;; such as pipefail are omitted from $- as in bash/dash.
(define (shell-option-flags rt)
  (apply string
         (for/list ([row (in-list option-specs)]
                    #:when (and (cadr row)
                                (shell-option-enabled? rt (car row))))
           (cadr row))))
