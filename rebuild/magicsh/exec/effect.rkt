#lang racket

;;; rebuild/magicsh/exec/effect.rkt
;;;
;;; Small semantic effect descriptor returned by run-source.  IO itself is
;;; capability-mediated; this list records notable executor/host events for
;;; tests, display panels and future session tooling.

(provide (struct-out effect))

(struct effect (kind detail) #:transparent)
