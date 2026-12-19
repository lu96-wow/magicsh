#lang racket

;;; rebuild/magicsh/exec/effect.rkt
;;;
;;; Small semantic effect descriptor returned by run-source.  IO itself is
;;; capability-mediated; this list records notable executor/host events for
;;; tests, display panels and future session tooling.

(provide (struct-out effect)
         effects-shell-exit-code)

(struct effect (kind detail) #:transparent)

;; Explicit shell `exit` is distinct from an ordinary command returning the
;; same status: runner records it as a semantic effect so the REPL host can
;; terminate instead of feeding a normal command-finished event back.
(define (effects-shell-exit-code effects)
  (for/first ([fx (in-list effects)]
              #:when (eq? (effect-kind fx) 'shell/exit))
    (effect-detail fx)))
