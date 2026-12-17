#lang racket

;;; magicsh - immutable shell state (environment, cwd, status)

(provide
 (struct-out shell-state)
 shell-state-ref shell-state-set shell-state-unset
 shell-state-with-status)

;; ── shell state ───────────────────────────────────────────────────────

(struct shell-state (env cwd status) #:transparent)

(define (shell-state-ref st name)
  (cond
    ;; Built-in shell variable: always reflects the current work path.
    [(string=? name "work-path") (shell-state-cwd st)]
    [else (hash-ref (shell-state-env st) name #f)]))

(define (shell-state-set st name value)
  (shell-state (hash-set (shell-state-env st) name value)
               (shell-state-cwd st)
               (shell-state-status st)))

(define (shell-state-unset st name)
  (shell-state (hash-remove (shell-state-env st) name)
               (shell-state-cwd st)
               (shell-state-status st)))



(define (shell-state-with-status st status)
  (shell-state (shell-state-env st) (shell-state-cwd st) status))
