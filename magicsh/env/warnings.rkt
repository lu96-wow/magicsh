#lang racket

;;; magicsh/env/warnings.rkt
;;;
;;; Shared override diagnostics for session and env operations.
;;;
;;; Warnings never reject an operation: duplicate names are allowed to
;;; override, but the conflict is reported so configuration layers and
;;; interactive redefinitions stay visible.  Pure config-env operations stay
;;; silent; warnings are emitted at the session/env convenience boundary.

(require "config.rkt"
         "command-spec.rkt")

(provide
 current-override-warnings?
 override-warnings-enabled?
 call-with-explicit-override
 with-explicit-override
 warn!
 warning-line
 emit-warning-lines
 entry-brief
 key-text
 table-override-warning-lines
 entry-override-warning-lines
 override-warning-lines
 warn-table-overrides
 warn-entry-override!
 warn-overrides)

;; Explicit override APIs parameterize this to #f while applying the operation.
;; Shell execution also checks the runtime `warn-overrides` shell option.
(define current-override-warnings? (make-parameter #t))

(define (override-warnings-enabled?)
  (current-override-warnings?))

(define (call-with-explicit-override thunk)
  (if (override-warnings-enabled?)
      (parameterize ([current-override-warnings? #f])
        (thunk))
      (thunk)))

(define-syntax-rule (with-explicit-override body ...)
  (call-with-explicit-override (λ () body ...)))

(define (warning-line fmt . args)
  (format "warning: ~a\n" (apply format fmt args)))

(define (emit-warning-lines lines [port (current-error-port)])
  (for ([line (in-list lines)])
    (display line port))
  (flush-output port))

(define (warn! fmt . args)
  (emit-warning-lines (list (apply warning-line fmt args))))

(define (entry-brief v)
  (cond
    [(config-tombstone? v) "<tombstone>"]
    [(command-spec? v)
     (format "~a ~a" (command-spec-kind v) (command-spec-name v))]
    [(command-ref? v)
     (define t (command-ref-target v))
     (cond
       [(symbol? t) (format "def ~a" t)]
       [(command-spec? t) (format "spec ~a" (command-spec-name t))]
       [else (format "~a" (command-ref-kind v))])]
    [else (format "~s" v)]))

(define (key-text k)
  (if (symbol? k) (symbol->string k) (format "~s" k)))

(define (entry-override-warning-lines action cat key old new
                                     #:even-if-equal? [even-if-equal? #f]
                                     #:old-present? [old-present? (and old #t)])
  (cond
    [(not (override-warnings-enabled?)) '()]
    [(not old-present?) '()]
    [(and (not even-if-equal?) (equal? old new)) '()]
    [(equal? old new)
     (list (warning-line "~a overrides ~a ~a: ~a (same value)"
                         action cat (key-text key) (entry-brief old)))]
    [else
     (list (warning-line "~a overrides ~a ~a: ~a -> ~a"
                         action cat (key-text key)
                         (entry-brief old) (entry-brief new)))]))

(define missing-key (gensym 'missing-key))

(define (table-override-warning-lines action cat base-table overlay-table)
  (define entries
    (sort (hash->list overlay-table)
          string<?
          #:key (λ (p) (key-text (car p)))))
  (append*
   (for/list ([p (in-list entries)])
     (define k (car p))
     (define new-v (cdr p))
     (define old-v (hash-ref base-table k missing-key))
     (if (eq? old-v missing-key)
         '()
         (entry-override-warning-lines action cat k old-v new-v
                                       #:old-present? #t)))))

(define (override-warning-lines action base overlay)
  (append
   (table-override-warning-lines action 'defs
                                 (config-env-command-defs base)
                                 (config-env-command-defs overlay))
   (table-override-warning-lines action 'bindings
                                 (config-env-shell-bindings base)
                                 (config-env-shell-bindings overlay))
   (table-override-warning-lines action 'vars
                                 (config-env-var-table base)
                                 (config-env-var-table overlay))
   (table-override-warning-lines action 'exports
                                 (config-env-export-table base)
                                 (config-env-export-table overlay))
   (table-override-warning-lines action 'meta
                                 (config-env-metadata base)
                                 (config-env-metadata overlay))))

(define (warn-table-overrides action cat base-table overlay-table)
  (emit-warning-lines
   (table-override-warning-lines action cat base-table overlay-table)))

(define (warn-entry-override! action cat key old new
                              #:even-if-equal? [even-if-equal? #f])
  (emit-warning-lines
   (entry-override-warning-lines action cat key old new
                                 #:even-if-equal? even-if-equal?)))

(define (warn-overrides action base overlay)
  (emit-warning-lines (override-warning-lines action base overlay)))
