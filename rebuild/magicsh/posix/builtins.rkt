#lang racket

;;; rebuild/magicsh/posix/builtins.rkt
;;;
;;; POSIX utility builtins beyond the core registry.  Handlers are split by
;;; concern under posix/builtins/*; this module is the registration surface
;;; used by exec/builtins.rkt.  `command` receives a builtin-handler resolver
;;; callback so it can bypass shell functions without a module cycle.

(require (only-in "builtins/command.rkt" make-builtin-command)
         "builtins/read.rkt"
         "builtins/getopts.rkt"
         "builtins/umask.rkt"
         "builtins/misc.rkt"
         "builtins/trap.rkt"
         "builtins/alias.rkt"
         "builtins/type.rkt")

(provide
 make-builtin-command
 builtin-read
 builtin-getopts
 builtin-umask
 builtin-readonly
 builtin-times
 builtin-hash
 builtin-trap
 builtin-alias
 builtin-unalias
 builtin-type
 run-exit-trap
 posix-builtin-entries)

(define (posix-builtin-entries lookup-builtin)
  (list
   (cons 'command (make-builtin-command lookup-builtin))
   (cons 'read builtin-read)
   (cons 'getopts builtin-getopts)
   (cons 'umask builtin-umask)
   (cons 'readonly builtin-readonly)
   (cons 'times builtin-times)
   (cons 'hash builtin-hash)
   (cons 'trap builtin-trap)
   (cons 'alias builtin-alias)
   (cons 'unalias builtin-unalias)
   (cons 'type builtin-type)))
