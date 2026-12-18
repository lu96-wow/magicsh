#lang racket

;;; magicsh - composable user configuration aggregate
;;;
;;; Each config/<area>.rkt module owns one concern:
;;;   * prompt.rkt   - shell / s-exp prompt styling
;;;   * builtins.rkt - built-in command table composition/overrides
;;;   * keymap.rkt   - layered input-mode key bindings (C-/M- chords)
;;;
;;; Add new modules here by requiring them and re-providing/composing their
;;; configuration values so the runner only depends on config/main.rkt.

(require "prompt.rkt"
         "builtins.rkt"
         "keymap.rkt")

(provide
 (all-from-out "prompt.rkt")
 (all-from-out "builtins.rkt")
 (all-from-out "keymap.rkt"))
