#lang racket

;;; rebuild/magicsh/posix/state.rkt
;;;
;;; Pure functional operations for POSIX-specific shell runtime registers
;;; living in runtime-env's immutable shell-state: trap table, command hash
;;; table, and getopts cursor.  Handlers use these helpers instead of touching
;;; runtime-env.extra or magic hash keys directly.

(require "../env/runtime.rkt"
         "../env/shell-state.rkt")

(provide
 runtime-env-traps
 runtime-env-with-traps
 runtime-env-set-trap
 runtime-env-remove-trap
 runtime-env-clear-traps
 runtime-env-hash-table
 runtime-env-with-hash-table
 runtime-env-set-hash-entry
 runtime-env-clear-hash-table
 runtime-env-getopts-cursor
 runtime-env-with-getopts-cursor)

;; ── trap table ────────────────────────────────────────────────────────

(define (runtime-env-traps rt)
  (shell-state-traps (runtime-env-shell-state rt)))

(define (runtime-env-with-traps rt table)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-traps (runtime-env-shell-state rt) table)))

(define (runtime-env-set-trap rt condition action)
  (runtime-env-with-traps rt
                          (hash-set (runtime-env-traps rt) condition action)))

(define (runtime-env-remove-trap rt condition)
  (runtime-env-with-traps rt
                          (hash-remove (runtime-env-traps rt) condition)))

(define (runtime-env-clear-traps rt)
  (runtime-env-with-traps rt (hash)))

;; ── command hash table ────────────────────────────────────────────────

(define (runtime-env-hash-table rt)
  (shell-state-hash-table (runtime-env-shell-state rt)))

(define (runtime-env-with-hash-table rt table)
  (runtime-env-with-shell-state
   rt
   (shell-state-with-hash-table (runtime-env-shell-state rt) table)))

(define (runtime-env-set-hash-entry rt name path)
  (runtime-env-with-hash-table rt
                               (hash-set (runtime-env-hash-table rt) name path)))

(define (runtime-env-clear-hash-table rt)
  (runtime-env-with-hash-table rt (hash)))

;; ── getopts cursor ────────────────────────────────────────────────────

(define (runtime-env-getopts-cursor rt)
  (shell-state-getopts (runtime-env-shell-state rt)))

(define (runtime-env-with-getopts-cursor rt cursor)
  (unless (or (not cursor) (getopts-cursor? cursor))
    (error 'runtime-env-with-getopts-cursor
           "expected #f or getopts-cursor, got: ~s" cursor))
  (runtime-env-with-shell-state
   rt
   (shell-state-with-getopts (runtime-env-shell-state rt) cursor)))
