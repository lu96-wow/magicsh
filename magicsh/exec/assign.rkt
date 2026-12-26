#lang racket

;;; magicsh/exec/assign.rkt
;;;
;;; Shell variable assignment helper honoring the `allexport` (`set -a`)
;;; option: when enabled, assignments also mark the variable for export.

(require "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/warnings.rkt"
         "../posix/options.rkt"
         "context.rkt"
         "io.rkt")

(provide assign-var)

(define (assign-var cfg rt name value [ctx #f])
  (define old (config-env-var-entry cfg name))
  (define cfg1 (config-env-set-var cfg name value))
  (define cfg2
    (if (shell-option-enabled? rt 'allexport)
        (config-env-set-exported cfg1 name #t)
        cfg1))
  (when (and ctx (shell-option-enabled? rt 'warn-overrides)
             old (not (config-tombstone? old)))
    (for ([line (in-list
                 (entry-override-warning-lines
                  'assignment 'vars name old
                  (config-env-var-entry cfg2 name)))])
      (io-write-err (sh-ctx-io ctx) line)))
  cfg2)
