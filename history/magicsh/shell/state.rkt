#lang racket

;;; magicsh - immutable shell state (environment, cwd, status, positional args)

(provide
 shell-state? shell-state
 shell-state-env shell-state-cwd shell-state-status shell-state-args
 shell-state-functions
 shell-state-ref shell-state-set shell-state-unset
 shell-state-set-function
 shell-state-with-status shell-state-with-cwd shell-state-with-args)

;; ── shell state ───────────────────────────────────────────────────────

;; Keep a 3-argument compatibility constructor while adding positional
;; parameters and shell function definitions.
(struct shell-state* (env cwd status args functions) #:transparent)

(define (shell-state env cwd status [args '()] [functions (hash)])
  (shell-state* env cwd status args functions))

(define shell-state? shell-state*?)
(define shell-state-env shell-state*-env)
(define shell-state-cwd shell-state*-cwd)
(define shell-state-status shell-state*-status)
(define shell-state-args shell-state*-args)
(define shell-state-functions shell-state*-functions)

(define (shell-state-ref st name)
  (cond
    ;; Built-in shell variable: always reflects the current work path.
    [(string=? name "work-path") (shell-state-cwd st)]
    [else (hash-ref (shell-state-env st) name #f)]))

(define (shell-state-set st name value)
  (shell-state (hash-set (shell-state-env st) name value)
               (shell-state-cwd st)
               (shell-state-status st)
               (shell-state-args st)
               (shell-state-functions st)))

(define (shell-state-unset st name)
  (shell-state (hash-remove (shell-state-env st) name)
               (shell-state-cwd st)
               (shell-state-status st)
               (shell-state-args st)
               (shell-state-functions st)))

(define (shell-state-set-function st name fn)
  (shell-state (shell-state-env st)
               (shell-state-cwd st)
               (shell-state-status st)
               (shell-state-args st)
               (hash-set (shell-state-functions st) name fn)))

(define (shell-state-with-status st status)
  (shell-state (shell-state-env st)
               (shell-state-cwd st)
               status
               (shell-state-args st)
               (shell-state-functions st)))

(define (shell-state-with-cwd st cwd)
  (shell-state (shell-state-env st)
               cwd
               (shell-state-status st)
               (shell-state-args st)
               (shell-state-functions st)))

(define (shell-state-with-args st args)
  (shell-state (shell-state-env st)
               (shell-state-cwd st)
               (shell-state-status st)
               args
               (shell-state-functions st)))
