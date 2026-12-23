#lang racket

;;; rebuild/magicsh/env/effective.rkt
;;;
;;; Derive execution-time views from (config-env + runtime-env).
;;; This is a pure function: it does not mutate Racket's process cwd/env.

(require "config.rkt"
         "runtime.rkt")

(provide
 effective-process-env
 shell-var-ref
 shell-var-value)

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
  ;; Tombstones mean "not defined in config-env": they delete inherited OS
  ;; entries, but runtime-derived builtins below still provide PWD/OLDPWD.
  (define deleted
    (for/list ([(name value) (in-hash (config-env-var-table cfg))]
               #:when (config-tombstone? value))
      name))
  (define base1 (hash-remove* base0 deleted))
  (define base2
    (hash-set (if oldpwd
                  (hash-set base1 "OLDPWD" oldpwd)
                  base1)
              "PWD" cwd))
  ;; Then exported variables (iterate the export table directly; order is
  ;; irrelevant for an environment hash and avoids sorting every spawn).
  (for/fold ([acc base2])
            ([(name exported) (in-hash (config-env-export-table cfg))])
    (cond
      [(not (eq? exported #t)) acc]
      [else
       (define raw (hash-ref (config-env-var-table cfg) name #f))
       (cond
         [(or (not raw) (config-tombstone? raw)) acc]
         [else (hash-set acc name (stringify-value raw))])])))

;; Runtime-derived shell variables (independent of config-env/inherited-env).
(define (runtime-derived-var rt name)
  (cond
    [(string=? name "work-path") (runtime-env-cwd rt)]
    [(string=? name "PWD") (runtime-env-cwd rt)]
    [(string=? name "OLDPWD") (runtime-env-previous-cwd rt)]
    [else #f]))

;; Lookup a shell variable.  Precedence:
;;   1. explicit value in config-env.var-table
;;   2. runtime-derived builtins (work-path / PWD / OLDPWD)
;;   3. config-env tombstone means "not defined in config-env": it still
;;      falls back to runtime-derived values above, but blocks inherited OS
;;      env and yields the empty-string placeholder when nothing derives a
;;      value
;;   4. inherited process environment as a final fallback
;; Returns #f only when the variable is absent everywhere.
(define (shell-var-ref cfg rt name)
  (define raw (config-env-var-entry cfg name))
  (cond
    [(and raw (not (config-tombstone? raw))) raw]
    [else
     (define derived (runtime-derived-var rt name))
     (cond
       [derived derived]
       [(config-tombstone? raw) ""]
       [else (hash-ref (runtime-env-inherited-env rt) name #f)])]))

;; Lookup with shell "unset" semantics: a tombstoned/absent variable returns
;; #f instead of the empty-string expansion placeholder.  Used by parameter
;; expansion operators where unset and set-to-empty must be distinguished.
(define (shell-var-value cfg rt name)
  (define raw (config-env-var-entry cfg name))
  (cond
    [(and raw (not (config-tombstone? raw))) raw]
    [else
     (define derived (runtime-derived-var rt name))
     (cond
       [derived derived]
       [(config-tombstone? raw) #f]
       [else (hash-ref (runtime-env-inherited-env rt) name #f)])]))
