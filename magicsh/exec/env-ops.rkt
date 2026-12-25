#lang racket

;;; magicsh/exec/env-ops.rkt
;;;
;;; Operable environment snapshots for s-expression shell code.
;;;
;;; `env` is an immutable snapshot object holding both a pure config-env and
;;; its canonical config-snapshot (version/data/digest).  All composition and
;;; query operations work on env values and never touch runtime-env.
;;;
;;; Composition:
;;;   (env-add env1 env2 env3 ...)   right-biased overlay of two or more envs
;;;   (env-merge ...) / (env-overlay ...)  aliases (0/1 envs allowed)
;;;
;;; Slices (each returns a smaller env value):
;;;   (env-ref-vars env)        vars + exports
;;;   (env-ref-repl-func env)   sh-def command definitions
;;;   (env-ref-shell-func env)  shell bindings + non-sh-def command definitions
;;;   (env-ref-shell env)       shell vars + options + shell funcs
;;;
;;; Single-entry modification operations are kept separate from env-add:
;;;   env-set-var / env-unset-var / env-set-exported / ...
;;;   env-define-sh / env-set-def / env-remove-def
;;;   env-command-doc / env-set-command-doc / env-remove-command-doc
;;;   env-bind-shell-command / env-unbind-shell-command
;;;   env-set-option / env-unset-option / env-set-meta
;;;
;;; Snapshot IO / session integration:
;;;   (load-env PATH)           -> env (validates snapshot digest)
;;;   (save-env ENV PATH)       -> env (overwrites PATH)
;;;   (save-env PATH)           -> saves current env
;;;   (current-env)             -> current session config as env
;;;   (env-use env)             -> install config-env into current session
;;;
;;; Also accepts raw config-env values wherever an env is expected and returns
;;; env snapshot objects from all constructors/combinators.

(require racket/list
         racket/path
         racket/string
         "../env/config.rkt"
         "../env/default.rkt"
         "../env/command-spec.rkt"
         "../env/snapshot.rkt"
         "session-hook.rkt")

(provide
 (struct-out env)
 env-digest env=?
 env-empty env-default env-current current-env env-use
 env-ref env-ref-vars env-ref-repl-func env-ref-shell-func env-ref-shell
 env-add env-merge env-overlay env-sub
 env-load load-env env-save save-env
 env-set-var env-unset-var
 env-set-exported env-set-exported-var env-unexport
 env-define-sh env-set-def env-remove-def
 env-command-doc env-set-command-doc env-remove-command-doc
 env-bind-shell-command env-bind env-unbind-shell-command
 env-set-option env-unset-option env-set-meta)

;; ── env snapshot object ───────────────────────────────────────────────

(struct env (config snapshot) #:transparent)

(define (config->env cfg)
  (unless (config-env? cfg)
    (error 'env "expected config-env, got: ~s" cfg))
  (env cfg (config-env-snapshot cfg)))

(define (ensure-config who v)
  (cond
    [(env? v) (env-config v)]
    [(config-env? v) v]
    [else (error who "expected env or config-env, got: ~s" v)]))

(define (ensure-env who v)
  (cond
    [(env? v) v]
    [(config-env? v) (config->env v)]
    [else (error who "expected env or config-env, got: ~s" v)]))

(define (env-digest e)
  (config-snapshot-digest (env-snapshot (ensure-env 'env-digest e))))

(define (env=? a b)
  (config-env=? (ensure-config 'env=? a) (ensure-config 'env=? b)))

(define (env-empty) (config->env empty-config-env))
(define (env-default) (config->env default-config-env))

;; ── current session ───────────────────────────────────────────────────

(define (env-current)
  (define-values (cfg _rt _rctx) (call-env-hook))
  (config->env cfg))

(define current-env env-current)

(define (env-use v)
  (define cfg (ensure-config 'env-use v))
  (call-config-set-hook cfg)
  (config->env cfg))

;; ── categories (used by env-ref / env-sub) ────────────────────────────

(define (category-name who type)
  (define raw
    (cond
      [(symbol? type) type]
      [(string? type) (string->symbol type)]
      [else (error who "category must be a symbol or string, got: ~s" type)]))
  (case raw
    [(defs command-defs def command command-specs) 'defs]
    [(bindings shell-bindings binding bind) 'bindings]
    [(vars var variables) 'vars]
    [(exports export) 'exports]
    [(options option) 'options]
    [(meta metadata) 'meta]
    [else
     (error who
            "unknown env category: ~a (expected defs|bindings|vars|exports|options|meta)"
            raw)]))

(define (resolve-config-and-type who a b)
  (cond
    [(or (env? a) (config-env? a))
     (values (ensure-config who a) (category-name who b))]
    [(or (env? b) (config-env? b))
     (values (ensure-config who b) (category-name who a))]
    [else
     (error who
            "expected env and category, got: ~s and ~s" a b)]))

(define (check-key-string who key)
  (unless (and (string? key) (positive? (string-length key)))
    (error who "name must be a non-empty string, got: ~s" key))
  key)

(define (check-key-symbol who key)
  (unless (symbol? key)
    (error who "definition key must be a symbol, got: ~s" key))
  key)

;; ── warnings / override diagnostics ───────────────────────────────────

(define (warn! fmt . args)
  (define err (current-error-port))
  (fprintf err "warning: ~a\n" (apply format fmt args))
  (flush-output err))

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

(define (warn-table-overrides cat base-table overlay-table)
  (define entries
    (sort (hash->list overlay-table)
          string<?
          #:key (λ (p) (key-text (car p)))))
  (for ([p (in-list entries)])
    (define k (car p))
    (define new-v (cdr p))
    (define old-v (hash-ref base-table k missing-key))
    (when (and (not (eq? old-v missing-key))
               (not (equal? old-v new-v)))
      (warn! "env-add overrides ~a ~a: ~a -> ~a"
             cat (key-text k) (entry-brief old-v) (entry-brief new-v)))))

(define (warn-overrides base overlay)
  (warn-table-overrides 'defs
                        (config-env-command-defs base)
                        (config-env-command-defs overlay))
  (warn-table-overrides 'bindings
                        (config-env-shell-bindings base)
                        (config-env-shell-bindings overlay))
  (warn-table-overrides 'vars
                        (config-env-var-table base)
                        (config-env-var-table overlay))
  (warn-table-overrides 'exports
                        (config-env-export-table base)
                        (config-env-export-table overlay))
  (warn-table-overrides 'options
                        (config-env-option-table base)
                        (config-env-option-table overlay))
  (warn-table-overrides 'meta
                        (config-env-metadata base)
                        (config-env-metadata overlay)))

;; ── env-add / overlay ─────────────────────────────────────────────────

;; Right-biased overlay of two or more env values (later env wins; tombstones
;; participate normally).  Same-name overrides are reported to stderr.
(define (env-add first second . rest)
  (define cfg0 (ensure-config 'env-add first))
  (define cfg1 (ensure-config 'env-add second))
  (warn-overrides cfg0 cfg1)
  (define acc0 (config-env-overlay cfg0 cfg1))
  (define cfg*
    (for/fold ([acc acc0]) ([e (in-list rest)])
      (define next (ensure-config 'env-add e))
      (warn-overrides acc next)
      (config-env-overlay acc next)))
  (config->env cfg*))

(define (env-merge . envs)
  (cond
    [(null? envs) (env-empty)]
    [(null? (cdr envs)) (ensure-env 'env-merge (car envs))]
    [else (apply env-add envs)]))

(define env-overlay env-merge)

;; ── env-ref: category data ────────────────────────────────────────────

(define missing-key (gensym 'missing-key))

(define (env-ref a b [key missing-key])
  (define-values (cfg cat) (resolve-config-and-type 'env-ref a b))
  (define has-key? (not (eq? key missing-key)))
  (case cat
    [(defs)
     (if has-key?
         (config-env-def cfg (check-key-symbol 'env-ref key))
         (config-env-defs cfg))]
    [(bindings)
     (if has-key?
         (config-env-binding cfg (check-key-string 'env-ref key))
         (config-env-bindings cfg))]
    [(vars)
     (if has-key?
         (config-env-var cfg (check-key-string 'env-ref key))
         (config-env-vars cfg))]
    [(exports)
     (if has-key?
         (config-env-exported? cfg (check-key-string 'env-ref key))
         (config-env-exports cfg))]
    [(options)
     (if has-key?
         (config-env-option cfg key #f)
         (config-env-options cfg))]
    [(meta)
     (if has-key?
         (hash-ref (config-env-meta cfg) key #f)
         (config-env-meta cfg))]))

;; ── env slices (each returns an env value) ────────────────────────────

(define (slice->env cfg defs bindings vars exports options meta)
  (config->env (config-env defs bindings vars exports options meta)))

(define (env-ref-vars v)
  (define cfg (ensure-config 'env-ref-vars v))
  (slice->env cfg
              (hash) (hash)
              (config-env-var-table cfg)
              (config-env-export-table cfg)
              (hash)
              ;; Preserve variable-related metadata such as readonly-vars.
              (config-env-metadata cfg)))

(define (env-ref-repl-func v)
  (define cfg (ensure-config 'env-ref-repl-func v))
  (define defs
    (for/hash ([(k spec) (in-hash (config-env-command-defs cfg))]
               #:when (and (command-spec? spec)
                           (eq? (command-spec-kind spec) 'sh-def)))
      (values k spec)))
  (slice->env cfg defs (hash) (hash) (hash) (hash) (hash)))

(define (shell-func-defs cfg)
  (for/hash ([(k spec) (in-hash (config-env-command-defs cfg))]
             #:when (or (config-tombstone? spec)
                        (and (command-spec? spec)
                             (not (eq? (command-spec-kind spec) 'sh-def)))))
    (values k spec)))

(define (env-ref-shell-func v)
  (define cfg (ensure-config 'env-ref-shell-func v))
  (slice->env cfg
              (shell-func-defs cfg)
              (config-env-shell-bindings cfg)
              (hash) (hash) (hash) (hash)))

(define (env-ref-shell v)
  (define cfg (ensure-config 'env-ref-shell v))
  (slice->env cfg
              (shell-func-defs cfg)
              (config-env-shell-bindings cfg)
              (config-env-var-table cfg)
              (config-env-export-table cfg)
              (config-env-option-table cfg)
              (config-env-metadata cfg)))

;; ── env-sub (category removal -> new env) ─────────────────────────────

(define (normalize-sub-keys who args)
  (define keys
    (cond
      [(and (= (length args) 1) (list? (car args))) (car args)]
      [else args]))
  (unless (and (pair? keys) (andmap (λ (k) (or (string? k) (symbol? k))) keys))
    (error who "expected one or more string/symbol keys"))
  keys)

(define (env-sub a b . args)
  (define-values (cfg cat) (resolve-config-and-type 'env-sub a b))
  (define (active-entry? v)
    (and v (not (config-tombstone? v))))
  (define (missing! kind key)
    (warn! "env-sub: no ~a entry for ~a" kind (key-text key)))
  (define (sub-one-key acc k)
    (cond
      [(eq? cat 'defs)
       (define key (check-key-symbol 'env-sub k))
       (if (active-entry? (config-env-def-entry acc key))
           (config-env-remove-def acc key)
           (begin (missing! 'defs key) acc))]
      [(eq? cat 'bindings)
       (define key (check-key-string 'env-sub k))
       (if (active-entry? (config-env-binding-entry acc key))
           (config-env-unbind-shell-command acc key)
           (begin (missing! 'bindings key) acc))]
      [(eq? cat 'vars)
       (define key (check-key-string 'env-sub k))
       (if (active-entry? (config-env-var-entry acc key))
           (config-env-unset-var acc key)
           (begin (missing! 'vars key) acc))]
      [(eq? cat 'exports)
       (define key (check-key-string 'env-sub k))
       (if (config-env-exported? acc key)
           (config-env-unexport acc key)
           (begin (missing! 'exports key) acc))]
      [(eq? cat 'options)
       (define old (hash-ref (config-env-option-table acc) k #f))
       (if (active-entry? old)
           (config-env-unset-option acc k)
           (begin (missing! 'options k) acc))]
      [(eq? cat 'meta)
       (define m (config-env-meta acc))
       (if (hash-has-key? m k)
           (config-env-with-meta acc (hash-remove m k))
           (begin (missing! 'meta k) acc))]))
  (define cfg*
    (cond
      [(and (eq? cat 'meta) (null? args))
       (if (zero? (hash-count (config-env-meta cfg)))
           (begin (warn! "env-sub: no meta entries to clear") cfg)
           (config-env-with-meta cfg (hash)))]
      [else
       (define keys (normalize-sub-keys 'env-sub args))
       (for/fold ([acc cfg]) ([k (in-list keys)])
         (sub-one-key acc k))]))
  (config->env cfg*))

;; ── single-entry env modification helpers ─────────────────────────────

(define (env-with-cfg who v f)
  (config->env (f (ensure-config who v))))

(define (env-set-var e name value)
  (env-with-cfg 'env-set-var e
                (λ (c) (config-env-set-var c name value))))

(define (env-unset-var e name)
  (env-with-cfg 'env-unset-var e
                (λ (c) (config-env-unset-var c name))))

(define (env-set-exported e name exported?)
  (env-with-cfg 'env-set-exported e
                (λ (c) (config-env-set-exported c name exported?))))

(define (env-set-exported-var e name value)
  (env-with-cfg 'env-set-exported-var e
                (λ (c) (config-env-set-exported-var c name value))))

(define (env-unexport e name)
  (env-with-cfg 'env-unexport e
                (λ (c) (config-env-unexport c name))))

(define (env-define-sh e header . body)
  (env-with-cfg 'env-define-sh e
                (λ (c) (apply config-env-define-sh c header body))))

(define (env-set-def e key spec)
  (env-with-cfg 'env-set-def e
                (λ (c) (config-env-set-def c key spec))))

(define (env-remove-def e key)
  (env-with-cfg 'env-remove-def e
                (λ (c) (config-env-remove-def c key))))

(define (env-command-doc e target)
  (config-env-command-doc (ensure-config 'env-command-doc e) target))

(define (env-set-command-doc e target doc)
  (env-with-cfg 'env-set-command-doc e
                (λ (c) (config-env-set-command-doc c target doc))))

(define (env-remove-command-doc e target)
  (env-with-cfg 'env-remove-command-doc e
                (λ (c) (config-env-remove-command-doc c target))))

(define (env-bind-shell-command e name target)
  (env-with-cfg 'env-bind-shell-command e
                (λ (c) (config-env-bind-shell-command c name target))))

(define env-bind env-bind-shell-command)

(define (env-unbind-shell-command e name)
  (env-with-cfg 'env-unbind-shell-command e
                (λ (c) (config-env-unbind-shell-command c name))))

(define (env-set-option e key value)
  (env-with-cfg 'env-set-option e
                (λ (c) (config-env-set-option c key value))))

(define (env-unset-option e key)
  (env-with-cfg 'env-unset-option e
                (λ (c) (config-env-unset-option c key))))

(define (env-set-meta e meta)
  (env-with-cfg 'env-set-meta e
                (λ (c) (config-env-with-meta c meta))))

;; ── snapshot load / save ──────────────────────────────────────────────

(define (path-string? x) (or (string? x) (path? x)))

(define (expand-snapshot-path who p)
  (unless (path-string? p)
    (error who "expected snapshot file path, got: ~s" p))
  (expand-user-path p))

(define (env-save a [b #f])
  (define e
    (cond
      [(and b (or (env? a) (config-env? a)) (path-string? b))
       (ensure-env 'env-save a)]
      [(and b (or (env? b) (config-env? b)) (path-string? a))
       (ensure-env 'env-save b)]
      [(and (not b) (path-string? a))
       (env-current)]
      [else
       (error 'env-save
              "expected (env-save PATH) or (env-save ENV PATH); got: ~s ~s"
              a b)]))
  (with-output-to-file (expand-snapshot-path 'env-save (if (path-string? b) b a))
    (λ ()
      (write (config-snapshot->sexpr (env-snapshot e)))
      (newline))
    #:exists 'truncate/replace)
  e)

(define (env-load path)
  (define path* (expand-snapshot-path 'env-load path))
  (define sx
    (call-with-input-file path*
      (λ (in) (read in))))
  (define snap (sexpr->config-snapshot sx))
  (define cfg (config-env-from-snapshot snap))
  (env cfg snap))

(define load-env env-load)
(define save-env env-save)
