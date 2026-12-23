#lang racket

;;; rebuild/magicsh/exec/lookup.rkt
;;;
;;; Pure command-name resolution shared by the process pipeline, compile
;;; layer, and invoker.  This module only inspects config-env; it never
;;; compiles or runs handlers.

(require "../env/config.rkt"
         "../env/command-spec.rkt"
         "../posix/builtin-meta.rkt")

(provide
 resolve-alias-target
 classify-command
 command-special?)

;; Resolve an alias payload (symbol / command-ref / command-spec) to a
;; command-spec, or #f when the target definition is missing.
(define (resolve-alias-target cfg payload)
  (cond
    [(symbol? payload) (config-env-def cfg payload)]
    [(command-ref? payload) (config-env-resolve-ref cfg payload)]
    [(command-spec? payload) payload]
    [else #f]))

;; Classify a shell command name against config-env.
;; Returns (values kind detail):
;;   'external        detail = external program name
;;   'in-process      detail = resolved command-spec (or #f for alias loop)
;;   'missing-command detail = command name (explicit tombstone)
;;   'missing-def     detail = command name (binding points to missing def)
(define (classify-command cfg name)
  (define entry (config-env-binding-entry cfg name))
  (cond
    [(config-tombstone? entry)
     (values 'missing-command name)]
    [(not entry)
     (values 'external name)]
    [else
     (define spec (config-env-resolve-ref cfg entry))
     (cond
       [(not spec) (values 'missing-def name)]
       [else
        (let loop ([spec spec] [depth 0])
          (cond
            [(>= depth 20) (values 'in-process #f)]
            [(eq? (command-spec-kind spec) 'external)
             (values 'external (command-spec-payload spec))]
            [(eq? (command-spec-kind spec) 'alias)
             (define target (resolve-alias-target cfg (command-spec-payload spec)))
             (if target
                 (loop target (add1 depth))
                 (values 'missing-def name))]
            [else (values 'in-process spec)]))])]))

;; True when the shell name resolves (through aliases) to a POSIX special
;; builtin.
(define (command-special? cfg name)
  (define-values (kind detail) (classify-command cfg name))
  (and (eq? kind 'in-process)
       (command-spec? detail)
       (command-spec-special? detail)))
