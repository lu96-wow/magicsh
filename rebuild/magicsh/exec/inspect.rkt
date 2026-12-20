#lang racket

;;; rebuild/magicsh/exec/inspect.rkt
;;;
;;; Human-readable printing of env snapshots and the current session
;;; environment.  Categories are kept visually separate:
;;;   - env snapshot sections: vars, exports, options, command-defs,
;;;     shell-bindings, meta
;;;   - current session adds runtime-env (cwd/OLDPWD/$?/args/env/extra)
;;;     and racket-context (requires/compile-cache)

(require racket/list
         racket/string
         "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/runtime.rkt"
         "../racket/context.rkt"
         "../syntax/display.rkt"
         "env-ops.rkt"
         "session-hook.rkt")

(provide
 env-print
 print-env
 env->lines)

(define (none-line) "  (none)")

(define (section-header name count)
  (format "[~a] (~a)" name count))

(define (sorted-entries table key->string)
  (sort (hash->list table)
        string<?
        #:key (λ (p) (key->string (car p)))))

(define (value->text v)
  (format "~s" v))

(define (format-sh-def-source src)
  (define forms (map (λ (f) (format "~s" f)) (sh-def-source-body src)))
  (define body-text
    (cond
      [(null? forms) "()"]
      [(null? (cdr forms)) (car forms)]
      [else (string-append "(" (string-join forms "; ") ")")]))
  (format "params=(~a) body=~a"
          (string-join (map symbol->string (sh-def-source-params src)) " ")
          body-text))

(define (spec-describe spec)
  (define kind (command-spec-kind spec))
  (define payload (command-spec-payload spec))
  (define detail
    (case kind
      [(builtin) (format "~a" payload)]
      [(external) (format "~s" payload)]
      [(sh-def) (format-sh-def-source payload)]
      [(shell-function)
       (format "~a" (stage-command->display
                     (shell-function-source-body payload)))]
      [else (value->text payload)]))
  (define eff (command-spec-env-effect spec))
  (define meta (command-spec-meta spec))
  (string-append
   (format "kind=~a" kind)
   (if (eq? eff 'none) "" (format " env-effect=~a" eff))
   (format " ~a" detail)
   (if (and (hash? meta) (positive? (hash-count meta)))
       (format " meta=~s" meta)
       "")))

(define (binding->line cfg name entry)
  (cond
    [(config-tombstone? entry)
     (format "  ~s -> <unbound>" name)]
    [else
     (define kind (command-ref-kind entry))
     (define target (command-ref-target entry))
     (cond
       [(eq? kind 'def)
        (define spec (config-env-def cfg target))
        (format "  ~s -> def ~a~a"
                name target
                (if spec
                    (format " (~a)" (command-spec-kind spec))
                    " (missing definition)"))]
       [(eq? kind 'spec)
        (format "  ~s -> captured spec (~a)"
                name (spec-describe target))]
       [else
        (format "  ~s -> ~a" name (value->text entry))])]))

;; Config sections in user-facing order: variables first, then definitions.
(define (config-env-section-lines cfg)
  (define defs (config-env-command-defs cfg))
  (define bindings (config-env-shell-bindings cfg))
  (define vars (config-env-var-table cfg))
  (define exports (config-env-export-table cfg))
  (define options (config-env-option-table cfg))
  (define meta (config-env-metadata cfg))
  (append
   (list (section-header 'vars (hash-count vars)))
   (if (zero? (hash-count vars))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries vars values))])
         (define k (car p))
         (define v (cdr p))
         (if (config-tombstone? v)
             (format "  ~a = <unset>" k)
             (format "  ~a = ~s" k v))))
   (list (section-header 'exports (hash-count exports)))
   (if (zero? (hash-count exports))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries exports values))])
         (define k (car p))
         (define v (cdr p))
         (format "  ~a: ~a" k
                 (cond
                   [(eq? v #t) "exported"]
                   [(config-tombstone? v) "<unexported>"]
                   [else (value->text v)]))))
   (list (section-header 'options (hash-count options)))
   (if (zero? (hash-count options))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries options
                                              (λ (k) (format "~a" k))))])
         (define k (car p))
         (define v (cdr p))
         (if (config-tombstone? v)
             (format "  ~a = <unset>" k)
             (format "  ~a = ~s" k v))))
   (list (section-header 'command-defs (hash-count defs)))
   (if (zero? (hash-count defs))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries defs symbol->string))])
         (define k (car p))
         (define v (cdr p))
         (if (config-tombstone? v)
             (format "  ~a -> <removed>" k)
             (format "  ~a: ~a" k (spec-describe v)))))
   (list (section-header 'shell-bindings (hash-count bindings)))
   (if (zero? (hash-count bindings))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries bindings values))])
         (binding->line cfg (car p) (cdr p))))
   (list (section-header 'meta (hash-count meta)))
   (if (zero? (hash-count meta))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries meta (λ (k) (format "~a" k))))])
         (format "  ~a = ~s" (car p) (cdr p))))))

(define (runtime-env-lines rt)
  (define inherited (runtime-env-inherited-env rt))
  (define extra (runtime-env-extra rt))
  (append
   '("=== runtime-env (session, not snapshot-able) ===")
   (list (format "  cwd: ~s" (runtime-env-cwd rt)))
   (list (format "  previous-cwd: ~s" (runtime-env-previous-cwd rt)))
   (list (format "  status: ~s" (runtime-env-status rt)))
   (list (format "  args: ~s" (runtime-env-args rt)))
   (list (string-append "  " (section-header 'inherited-env
                                             (hash-count inherited))))
   (if (zero? (hash-count inherited))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries inherited values))])
         (format "  ~a = ~s" (car p) (cdr p))))
   (list (string-append "  " (section-header 'extra (hash-count extra))))
   (if (zero? (hash-count extra))
       (list (none-line))
       (for/list ([p (in-list (sorted-entries extra (λ (k) (format "~a" k))))])
         (format "  ~a = ~s" (car p) (cdr p))))))

(define (racket-context-lines rctx)
  (list "=== racket-context (session, not snapshot-able) ==="
        (string-append "  " (section-header 'requires
                                            (length (racket-context-requires rctx))))
        (if (null? (racket-context-requires rctx))
            (none-line)
            (format "  ~s" (racket-context-requires rctx)))
        "  [compile-cache]"
        (format "  generation: ~a" (racket-context-generation rctx))
        (format "  entries: ~a" (hash-count (racket-context-cache rctx)))))

(define (snapshot-env-lines v)
  (define cfg
    (cond
      [(env? v) (env-config v)]
      [(config-env? v) v]
      [else (error 'env-print "expected env or config-env, got: ~s" v)]))
  (append
   (list "=== env snapshot ===")
   (list (format "digest: ~a" (env-digest v)))
   (config-env-section-lines cfg)))

(define (current-session-env-lines)
  (define-values (cfg rt rctx) (call-env-hook))
  (unless (config-env? cfg)
    (error 'env-print "active environment hook did not return a config-env"))
  (unless (runtime-env? rt)
    (error 'env-print "active environment hook did not return a runtime-env"))
  (append
   (list "=== config-env (snapshot-able) ===")
   (list (format "digest: ~a" (env-digest cfg)))
   (config-env-section-lines cfg)
   (runtime-env-lines rt)
   (if (racket-context? rctx)
       (racket-context-lines rctx)
       '())))

(define (env->lines [target #f])
  (cond
    [(not target) (current-session-env-lines)]
    [(or (env? target) (config-env? target)) (snapshot-env-lines target)]
    [(output-port? target) (current-session-env-lines)]
    [else (error 'env->lines "expected env, config-env, or output port; got: ~s"
                 target)]))

(define (env-print [arg #f] [port #f])
  (define lines
    (cond
      [(not arg) (current-session-env-lines)]
      [(output-port? arg) (current-session-env-lines)]
      [(or (env? arg) (config-env? arg)) (snapshot-env-lines arg)]
      [else
       (error 'env-print
              "expected no argument, env snapshot, config-env, or output port; got: ~s"
              arg)]))
  (define out
    (cond
      [port port]
      [(and arg (output-port? arg)) arg]
      [else (current-output-port)]))
  (unless (output-port? out)
    (error 'env-print "expected output port, got: ~s" out))
  (for ([line (in-list lines)])
    (write-string line out)
    (newline out))
  (flush-output out)
  (void))

(define print-env env-print)
