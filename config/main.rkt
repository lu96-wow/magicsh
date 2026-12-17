#lang racket

;;; magicsh - composable user configuration aggregate
;;;
;;; Each config/<area>.rkt module owns one concern:
;;;   * prompt.rkt   - shell / s-exp prompt styling
;;;   * builtins.rkt - built-in command table composition/overrides
;;;
;;; Add new modules here by requiring them and re-providing/composing their
;;; configuration values so the runner only depends on config/main.rkt.

(require "prompt.rkt"
         "builtins.rkt")

(provide
 (all-from-out "prompt.rkt")
 (all-from-out "builtins.rkt"))
