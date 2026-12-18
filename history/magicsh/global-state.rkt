#lang racket

;;; magicsh - process-wide mutable shell global state
;;;
;;; Responsibility:
;;;   * own the canonical work-path (current working directory) and the last
;;;     shell-state snapshot (environment + cwd + status)
;;;   * expose work-path as the built-in shell/s-expression variable source
;;;   * keep the shell state synchronized with Racket's process cwd/env
;;;
;;; The shell execution layer still passes immutable shell-state values; this
;;; module is the single global store between commands (used by `cd`, the
;;; s-exp namespace's `work-path`, and prompt configuration).

(require "shell/state.rkt"
         "shell/control.rkt")

(provide
 work-path set-work-path!
 global-shell-state set-global-shell-state!
 reset-global-state!
 refresh-global-state-from-process!
 clean-path-string
 process-environment-hash)

;; ── process snapshot helpers ──────────────────────────────────────────

(define (clean-path-string p)
  (define s (path->string p))
  (if (and (> (string-length s) 1)
           (char=? (string-ref s (sub1 (string-length s))) #\/))
      (substring s 0 (sub1 (string-length s)))
      s))

(define (process-environment-hash)
  (define ev (current-environment-variables))
  (for/hash ([name (in-list (environment-variables-names ev))])
    (define key (bytes->string/locale name #\?))
    (define val (environment-variables-ref ev name))
    (values key (if val (bytes->string/locale val #\?) ""))))

(define (process-env-set! name value)
  (environment-variables-set!
   (current-environment-variables)
   (string->bytes/locale name (char->integer #\?))
   (if value (string->bytes/locale value (char->integer #\?)) #f)
   void))

(define (process-shell-state)
  (shell-state (process-environment-hash)
               (clean-path-string (current-directory))
               (current-shell-status)))

;; ── global state cell ─────────────────────────────────────────────────

(define state-box (box #f))

(define (global-shell-state)
  (or (unbox state-box)
      (let ([st (process-shell-state)])
        (set-box! state-box st)
        st)))

(define (set-global-shell-state! st)
  (unless (shell-state? st)
    (error 'set-global-shell-state! "expected shell-state, got: ~s" st))
  (set-box! state-box st))

(define (reset-global-state! [st #f])
  (set-global-shell-state! (or st (process-shell-state))))

;; Adopt external changes made to Racket's current-directory / process env
;; (for example from user code or tests) while keeping the global cell as
;; the single snapshot handed to shell commands.
(define (refresh-global-state-from-process!)
  (define st (process-shell-state))
  (set-global-shell-state! st)
  st)

;; ── work-path ─────────────────────────────────────────────────────────

(define (work-path)
  (shell-state-cwd (global-shell-state)))

(define (set-work-path! p)
  (unless (string? p)
    (error 'set-work-path! "work-path must be a string, got: ~s" p))
  (define target (simplify-path (path->complete-path p (current-directory))))
  (unless (directory-exists? target)
    (error 'set-work-path! "no such directory: ~a" p))
  (define cwd (clean-path-string target))
  (define st (global-shell-state))
  (define old (shell-state-cwd st))
  (define env (hash-set (hash-set (shell-state-env st) "OLDPWD" old) "PWD" cwd))
  (set-global-shell-state! (shell-state env cwd (shell-state-status st)
                                         (shell-state-args st)
                                         (shell-state-functions st)))
  (current-directory cwd)
  (process-env-set! "OLDPWD" old)
  (process-env-set! "PWD" cwd)
  cwd)
