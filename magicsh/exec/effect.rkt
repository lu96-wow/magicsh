#lang racket

;;; magicsh/exec/effect.rkt
;;;
;;; Small semantic effect descriptor returned by run-source.  IO itself is
;;; capability-mediated; this list records notable executor/host events for
;;; tests, display views and future session tooling.

(provide (struct-out effect)
         effects-shell-exit-code
         effect-log-add
         effect-log-add-many
         effect-log->list)

(struct effect (kind detail) #:transparent)

;; Effects are accumulated in reverse chronological order internally (O(1)
;; append) and materialized as a chronological list only when observed.
(define (effect-log-add log kind detail)
  (cons (effect kind detail) log))

(define (effect-log-add-many log fxs)
  (if (null? fxs)
      log
      (append (reverse fxs) log)))

(define (effect-log->list log)
  (reverse log))

;; Explicit shell `exit` is distinct from an ordinary command returning the
;; same status: runner records it as a semantic effect so the REPL host can
;; terminate instead of feeding a normal command-finished event back.
(define (effects-shell-exit-code effects)
  (for/first ([fx (in-list effects)]
              #:when (eq? (effect-kind fx) 'shell/exit))
    (effect-detail fx)))
