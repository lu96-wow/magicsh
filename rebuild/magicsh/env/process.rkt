#lang racket

;;; rebuild/magicsh/env/process.rkt
;;;
;;; Boundary helpers for inspecting/building process environment values.
;;; These are only used by the host/startup adapter; config-env and
;;; runtime-env remain plain data.

(provide
 clean-path-string
 process-environment-hash
 environment-variables->hash
 hash->environment-variables)

(define (clean-path-string p)
  (define s (if (path? p) (path->string p) (format "~a" p)))
  (if (and (> (string-length s) 1)
           (char=? (string-ref s (sub1 (string-length s))) #\/))
      (substring s 0 (sub1 (string-length s)))
      s))

(define (environment-variables->hash ev)
  (for/hash ([name (in-list (environment-variables-names ev))])
    (define key (bytes->string/locale name #\?))
    (define val (environment-variables-ref ev name))
    (values key (if val (bytes->string/locale val #\?) ""))))

(define (process-environment-hash [ev (current-environment-variables)])
  (environment-variables->hash ev))

(define (hash->environment-variables env)
  (define ev (make-environment-variables))
  (for ([(name value) (in-hash env)])
    (environment-variables-set!
     ev
     (string->bytes/locale name (char->integer #\?))
     (string->bytes/locale (if (string? value) value (format "~a" value)) (char->integer #\?))
     void))
  ev)
