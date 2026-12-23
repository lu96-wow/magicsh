#lang racket

;;; rebuild/magicsh/exec/assign.rkt
;;;
;;; Shell variable assignment helper honoring the `allexport` (`set -a`)
;;; option: when enabled, assignments also mark the variable for export.

(require "../env/config.rkt"
         "../env/runtime.rkt"
         "../posix/options.rkt")

(provide assign-var)

(define (assign-var cfg rt name value)
  (define cfg1 (config-env-set-var cfg name value))
  (if (shell-option-enabled? rt 'allexport)
      (config-env-set-exported cfg1 name #t)
      cfg1))
