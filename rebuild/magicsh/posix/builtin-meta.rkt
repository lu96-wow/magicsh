#lang racket

;;; rebuild/magicsh/posix/builtin-meta.rkt
;;;
;;; Builtin metadata shared by default configuration, resolution, and the
;;; execution boundary.  POSIX special builtins have assignment/error
;;; semantics distinct from regular builtins; their provenance is stored in
;;; command-spec meta so snapshots preserve it, while the static id set keeps
;;; older/custom builtin specs classified correctly.

(require "../env/command-spec.rkt")

(provide
 special-builtin-ids
 special-builtin-id?
 command-spec-special?
 builtin-special-meta)

(define special-builtin-ids
  (list (string->symbol ":")
        (string->symbol ".")
        'break 'continue 'eval 'exec 'exit 'export 'readonly 'return
        'set 'shift 'times 'trap 'unset 'source))

(define (special-builtin-id? id)
  (and (memq id special-builtin-ids) #t))

(define (builtin-special-meta id)
  (if (special-builtin-id? id)
      (hash 'special? #t)
      (hash)))

(define (command-spec-special? spec)
  (and (command-spec? spec)
       (eq? (command-spec-kind spec) 'builtin)
       (or (eq? #t (hash-ref (command-spec-meta spec) 'special? #f))
           (special-builtin-id? (command-spec-payload spec)))
       #t))
