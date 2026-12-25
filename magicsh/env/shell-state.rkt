#lang racket

;;; magicsh/env/shell-state.rkt
;;;
;;; Immutable shell runtime registers stored as one structured field of
;;; runtime-env.  These values are per-session/process state and are never
;;; snapshotted:
;;;   options      : hash symbol -> #t
;;;   aliases      : hash string -> string
;;;   traps        : hash condition -> action
;;;   hash-table   : hash command name -> resolved path
;;;   getopts      : #f or getopts-cursor
;;;   umask        : exact-nonnegative-integer
;;;   shell-name   : $0 string
;;;   last-bg-pid  : $! pid or #f
;;;   fd-table     : shell fd table (see env/fd.rkt)

(require racket/file)

(provide
 (struct-out shell-state)
 (struct-out getopts-cursor)
 initial-process-umask
 make-shell-state
 default-shell-state
 shell-state-with-options
 shell-state-with-aliases
 shell-state-with-traps
 shell-state-with-hash-table
 shell-state-with-getopts
 shell-state-with-umask
 shell-state-with-shell-name
 shell-state-with-last-bg-pid
 shell-state-with-fd-table)

;; Linux exposes the inherited process umask in /proc/self/status.  Fall back
;; to the conventional 0022 when the file is unavailable.
(define (initial-process-umask)
  (with-handlers ([exn? (λ (_e) #o022)])
    (define s (file->string "/proc/self/status"))
    (define m (regexp-match #rx"Umask:[ \t]*([0-7]+)" s))
    (or (and m (string->number (cadr m) 8)) #o022)))

(struct getopts-cursor (optind offset) #:transparent)

(struct shell-state
  (options aliases traps hash-table getopts umask shell-name last-bg-pid fd-table)
  #:transparent)

(define (check-hash who v)
  (unless (hash? v)
    (error who "expected hash, got: ~s" v))
  v)

(define (make-shell-state
         #:options [options (hash)]
         #:aliases [aliases (hash)]
         #:traps [traps (hash)]
         #:hash-table [hash-table (hash)]
         #:getopts [getopts #f]
         #:umask [umask (initial-process-umask)]
         #:shell-name [shell-name "magicsh"]
         #:last-bg-pid [last-bg-pid #f]
         #:fd-table [fd-table (hash)])
  (check-hash 'make-shell-state options)
  (check-hash 'make-shell-state aliases)
  (check-hash 'make-shell-state traps)
  (check-hash 'make-shell-state hash-table)
  (check-hash 'make-shell-state fd-table)
  (unless (or (not getopts) (getopts-cursor? getopts))
    (error 'make-shell-state "expected #f or getopts-cursor, got: ~s" getopts))
  (unless (and (exact-integer? umask) (<= 0 umask) (<= umask #o7777))
    (error 'make-shell-state "invalid umask: ~s" umask))
  (unless (string? shell-name)
    (error 'make-shell-state "expected string shell-name, got: ~s" shell-name))
  (unless (or (not last-bg-pid)
              (and (exact-integer? last-bg-pid) (> last-bg-pid 0)))
    (error 'make-shell-state "expected positive pid or #f, got: ~s" last-bg-pid))
  (shell-state options aliases traps hash-table getopts umask
               shell-name last-bg-pid fd-table))

(define default-shell-state
  (make-shell-state))

(define (shell-state-with-options st v)
  (check-hash 'shell-state-with-options v)
  (if (eq? v (shell-state-options st))
      st
      (struct-copy shell-state st [options v])))

(define (shell-state-with-aliases st v)
  (check-hash 'shell-state-with-aliases v)
  (if (eq? v (shell-state-aliases st))
      st
      (struct-copy shell-state st [aliases v])))

(define (shell-state-with-traps st v)
  (check-hash 'shell-state-with-traps v)
  (if (eq? v (shell-state-traps st))
      st
      (struct-copy shell-state st [traps v])))

(define (shell-state-with-hash-table st v)
  (check-hash 'shell-state-with-hash-table v)
  (if (eq? v (shell-state-hash-table st))
      st
      (struct-copy shell-state st [hash-table v])))

(define (shell-state-with-getopts st v)
  (unless (or (not v) (getopts-cursor? v))
    (error 'shell-state-with-getopts "expected #f or getopts-cursor, got: ~s" v))
  (if (eq? v (shell-state-getopts st))
      st
      (struct-copy shell-state st [getopts v])))

(define (shell-state-with-umask st v)
  (unless (and (exact-integer? v) (<= 0 v) (<= v #o7777))
    (error 'shell-state-with-umask "invalid umask: ~s" v))
  (if (= v (shell-state-umask st))
      st
      (struct-copy shell-state st [umask v])))

(define (shell-state-with-shell-name st v)
  (unless (string? v)
    (error 'shell-state-with-shell-name "expected string, got: ~s" v))
  (if (string=? v (shell-state-shell-name st))
      st
      (struct-copy shell-state st [shell-name v])))

(define (shell-state-with-last-bg-pid st v)
  (unless (or (not v) (and (exact-integer? v) (> v 0)))
    (error 'shell-state-with-last-bg-pid
           "expected positive pid or #f, got: ~s" v))
  (if (equal? v (shell-state-last-bg-pid st))
      st
      (struct-copy shell-state st [last-bg-pid v])))

(define (shell-state-with-fd-table st v)
  (check-hash 'shell-state-with-fd-table v)
  (if (eq? v (shell-state-fd-table st))
      st
      (struct-copy shell-state st [fd-table v])))
