#lang racket

;;; rebuild/magicsh/env/diff.rkt
;;;
;;; Pure diff algebra over two config-env values (defs/bindings/vars/exports/
;;; options/meta).  Independent of serialization/codec so consumers such as
;;; session-config-diff or UI panels do not pull snapshot codecs.

(require racket/list
         racket/set
         "config.rkt")

(provide
 (struct-out config-diff)
 config-env-diff
 config-diff-empty?
 config-diff->sexpr)

;; ── diff ──────────────────────────────────────────────────────────────

(struct config-diff
  (added-defs removed-defs changed-defs
   added-bindings removed-bindings changed-bindings
   added-vars removed-vars changed-vars
   exports-changed
   options-changed meta-changed)
  #:transparent)

(define (active-entry? v)
  (and v (not (config-tombstone? v))))

(define (diff-map base-map target-map key<?)
  (define keys
    (sort (set->list
           (set-union (list->set (hash-keys base-map))
                      (list->set (hash-keys target-map))))
          key<?))
  (for/fold ([added '()] [removed '()] [changed '()])
            ([k (in-list keys)])
    (define b (hash-ref base-map k #f))
    (define t (hash-ref target-map k #f))
    (cond
      [(and (active-entry? t) (not (active-entry? b)))
       (values (cons k added) removed changed)]
      [(and (active-entry? b) (not (active-entry? t)))
       (values added (cons k removed) changed)]
      [(and (active-entry? b) (active-entry? t) (not (equal? b t)))
       (values added removed (cons k changed))]
      [else (values added removed changed)])))

(define (diff-exports base-map target-map)
  (define keys
    (sort (set->list
           (set-union (list->set (hash-keys base-map))
                      (list->set (hash-keys target-map))))
          string<?))
  (for/list ([k (in-list keys)]
             #:when (not (eq? (eq? #t (hash-ref base-map k #f))
                              (eq? #t (hash-ref target-map k #f)))))
    k))

(define (config-env-diff base target)
  (unless (config-env? base)
    (error 'config-env-diff "base must be config-env, got: ~s" base))
  (unless (config-env? target)
    (error 'config-env-diff "target must be config-env, got: ~s" target))
  (define-values (add-d rem-d chg-d)
    (diff-map (config-env-command-defs base)
              (config-env-command-defs target)
              symbol<?))
  (define-values (add-b rem-b chg-b)
    (diff-map (config-env-shell-bindings base)
              (config-env-shell-bindings target)
              string<?))
  (define-values (add-v rem-v chg-v)
    (diff-map (config-env-var-table base)
              (config-env-var-table target)
              string<?))
  (config-diff (reverse add-d) (reverse rem-d) (reverse chg-d)
               (reverse add-b) (reverse rem-b) (reverse chg-b)
               (reverse add-v) (reverse rem-v) (reverse chg-v)
               (diff-exports (config-env-export-table base)
                             (config-env-export-table target))
               (not (equal? (config-env-options base)
                            (config-env-options target)))
               (not (equal? (config-env-metadata base)
                            (config-env-metadata target)))))

(define (config-diff-empty? d)
  (and (null? (config-diff-added-defs d))
       (null? (config-diff-removed-defs d))
       (null? (config-diff-changed-defs d))
       (null? (config-diff-added-bindings d))
       (null? (config-diff-removed-bindings d))
       (null? (config-diff-changed-bindings d))
       (null? (config-diff-added-vars d))
       (null? (config-diff-removed-vars d))
       (null? (config-diff-changed-vars d))
       (null? (config-diff-exports-changed d))
       (not (config-diff-options-changed d))
       (not (config-diff-meta-changed d))))

(define (config-diff->sexpr d)
  `(config-diff
    (added-defs ,(config-diff-added-defs d))
    (removed-defs ,(config-diff-removed-defs d))
    (changed-defs ,(config-diff-changed-defs d))
    (added-bindings ,(config-diff-added-bindings d))
    (removed-bindings ,(config-diff-removed-bindings d))
    (changed-bindings ,(config-diff-changed-bindings d))
    (added-vars ,(config-diff-added-vars d))
    (removed-vars ,(config-diff-removed-vars d))
    (changed-vars ,(config-diff-changed-vars d))
    (exports-changed ,(config-diff-exports-changed d))
    (options-changed ,(config-diff-options-changed d))
    (meta-changed ,(config-diff-meta-changed d))))

