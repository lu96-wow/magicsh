#lang racket

;;; rebuild/magicsh/env/effective.rkt
;;;
;;; Derive execution-time views from (config-env + runtime-env).
;;; This is a pure function: it does not mutate Racket's process cwd/env.

(require "../env/config.rkt"
         "../env/runtime.rkt")

(provide
 effective-process-env
 shell-var-ref)

(define (stringify-value v)
  (cond
    [(string? v) v]
    [(bytes? v) (bytes->string/utf-8 v #\uFFFD)]
    [(symbol? v) (symbol->string v)]
    [else (format "~a" v)]))

(define (hash-remove* h keys)
  (for/fold ([acc h]) ([k (in-list keys)])
    (hash-remove acc k)))

;; Child-process environment:
;;   inherited process env
;;   + PWD / OLDPWD derived from runtime cwd
;;   + explicit tombstone deletions from config vars
;;   + exported config vars (overriding inherited)
(define (effective-process-env cfg rt [inherited #f])
  (define base0 (or inherited (runtime-env-inherited-env rt)))
  (define cwd (runtime-env-cwd rt))
  (define oldpwd (runtime-env-previous-cwd rt))
  (define base1
    (hash-set (if oldpwd
                  (hash-set base0 "OLDPWD" oldpwd)
                  base0)
              "PWD" cwd))
  ;; Apply raw tombstone-aware var overrides for deletions first.
  (define deleted
    (for/list ([(name value) (in-hash (config-env-var-table cfg))]
               #:when (config-tombstone? value))
      name))
  (define base2 (hash-remove* base1 deleted))
  ;; Then exported variables.
  (for/fold ([acc base2]) ([name (in-list (config-env-exports cfg))])
    (define value (config-env-var cfg name))
    (cond
      [value (hash-set acc name (stringify-value value))]
      [else acc])))

;; Lookup a shell variable with runtime-derived builtins + config vars.
;; Returns #f when absent.  Does not consult inherited-env because that is
;; host/process state, not shell configuration.
(define (shell-var-ref cfg rt name)
  (cond
    [(string=? name "work-path") (runtime-env-cwd rt)]
    [(string=? name "PWD") (runtime-env-cwd rt)]
    [(and (string=? name "OLDPWD") (runtime-env-previous-cwd rt))
     (runtime-env-previous-cwd rt)]
    [else
     (define raw (config-env-var-entry cfg name))
     (cond
       [(config-tombstone? raw) #f]
       [raw raw]
       [else (hash-ref (runtime-env-inherited-env rt) name #f)])]))
