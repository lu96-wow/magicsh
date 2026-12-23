#lang racket

;;; magicsh/env/snapshot.rkt
;;;
;;; Serialization codec, canonical digest and snapshot envelope for config-env.
;;; Pure config-env algebra (diff/overlay) lives in env/diff.rkt and
;;; env/config.rkt.  Only config-env data participates: no cwd, inherited
;;; process env, $?, jobs, Racket namespace state or compiled closures.

(require racket/list
         racket/set
         racket/string
         file/sha1
         "command-spec.rkt"
         "config.rkt"
         "arg-spec.rkt"
         "../ast/io.rkt")

(provide
 config-env->sexpr
 sexpr->config-env
 config-env-digest
 config-env=?

 (struct-out config-snapshot)
 current-config-snapshot-version
 config-env-snapshot
 config-env-from-snapshot
 config-snapshot->sexpr
 sexpr->config-snapshot)

(define config-format-version 1)
(define current-config-snapshot-version 1)

;; ── canonical data encoding ───────────────────────────────────────────

(define (key-sort-key k)
  (format "~a:~s" (cond [(symbol? k) "sym"]
                        [(string? k) "str"]
                        [else "val"])
          k))

(define (sorted-hash-entries h)
  (sort (hash->list h)
        string<?
        #:key (λ (p) (key-sort-key (car p)))))

;; Lists are explicitly tagged with a private tag so that ordinary list values
;; such as '(hash 1 2), '(pair 1 2), '(vector 1) or '(tombstone) cannot be
;; mistaken for composite-type encodings when a snapshot is read back.  The
;; decoder still accepts legacy untagged lists for snapshots written before
;; this tag was introduced.
(define list-tag 'magicsh-list)

(define (value->sexpr v)
  (cond
    [(config-tombstone? v) '(tombstone)]
    [(hash? v)
     `(hash ,@(for/list ([e (in-list (sorted-hash-entries v))])
                (list (value->sexpr (car e)) (value->sexpr (cdr e)))))]
    [(list? v) `(,list-tag ,@(map value->sexpr v))]
    [(pair? v) `(pair ,(value->sexpr (car v)) ,(value->sexpr (cdr v)))]
    [(vector? v) `(vector ,@(map value->sexpr (vector->list v)))]
    [else v]))

(define (sexpr->value v)
  (cond
    [(equal? v '(tombstone)) tombstone]
    [(and (pair? v) (eq? (car v) list-tag))
     (map sexpr->value (cdr v))]
    [(and (pair? v) (eq? (car v) 'hash))
     (for/hash ([entry (in-list (cdr v))])
       (values (sexpr->value (car entry))
               (sexpr->value (cadr entry))))]
    [(and (pair? v) (eq? (car v) 'pair) (= (length v) 3))
     (cons (sexpr->value (cadr v)) (sexpr->value (caddr v)))]
    [(and (pair? v) (eq? (car v) 'vector))
     (list->vector (map sexpr->value (cdr v)))]
    [(list? v) (map sexpr->value v)]
    [else v]))

(define (tombstone-sexpr? v)
  (equal? v '(tombstone)))

(define (value-or-tombstone->sexpr v)
  (if (config-tombstone? v)
      '(tombstone)
      (value->sexpr v)))

(define (sexpr->value-or-tombstone v)
  (cond
    [(tombstone-sexpr? v) tombstone]
    [else (sexpr->value v)]))

;; ── command-spec / command-ref encoding ──────────────────────────────

(define (sh-def-source->sexpr src)
  `(sh-def-source
    (name ,(sh-def-source-name src))
    (params ,(sh-def-source-params src))
    (body ,@(sh-def-source-body src))))

(define (sexpr->sh-def-source v)
  (unless (and (pair? v) (eq? (car v) 'sh-def-source))
    (error 'sexpr->sh-def-source "expected sh-def-source, got: ~s" v))
  (define fields (cdr v))
  (define (field key)
    (define entry (assoc key fields))
    (unless entry
      (error 'sexpr->sh-def-source "missing ~s in ~s" key v))
    (cadr entry))
  (define name (field 'name))
  (define params (field 'params))
  (define body-entry (assoc 'body fields))
  (unless body-entry
    (error 'sexpr->sh-def-source "missing body in ~s" v))
  (unless (symbol? name)
    (error 'sexpr->sh-def-source "name must be symbol: ~s" name))
  (unless (and (list? params) (andmap param-decl? params))
    (error 'sexpr->sh-def-source "params must be parameter declarations: ~s"
           params))
  (sh-def-source name params (cdr body-entry)))

(define (command-spec->sexpr spec)
  `(command-spec
    (name ,(command-spec-name spec))
    (kind ,(command-spec-kind spec))
    (payload ,(cond
                [(eq? (command-spec-kind spec) 'sh-def)
                 (sh-def-source->sexpr (command-spec-payload spec))]
                [(eq? (command-spec-kind spec) 'shell-function)
                 `(shell-function-source
                   ,(ast->sexpr (shell-function-source-body
                                 (command-spec-payload spec))))]
                [else (value->sexpr (command-spec-payload spec))]))
    (env-effect ,(command-spec-env-effect spec))
    (meta ,(value->sexpr (command-spec-meta spec)))))

(define (sexpr->command-spec v)
  (unless (and (pair? v) (eq? (car v) 'command-spec))
    (error 'sexpr->command-spec "expected command-spec, got: ~s" v))
  (define fields (cdr v))
  (define (field key)
    (define entry (assoc key fields))
    (unless entry
      (error 'sexpr->command-spec "missing ~s in ~s" key v))
    (cadr entry))
  (define name (field 'name))
  (define kind (field 'kind))
  (define payload-raw (field 'payload))
  (define env-effect (field 'env-effect))
  (define meta (sexpr->value (field 'meta)))
  (unless (command-kind? kind)
    (error 'sexpr->command-spec "unknown command kind: ~s" kind))
  (unless (env-effect? env-effect)
    (error 'sexpr->command-spec "invalid env-effect: ~s" env-effect))
  (unless (hash? meta)
    (error 'sexpr->command-spec "meta must decode to hash: ~s" meta))
  (define payload
    (cond
      [(eq? kind 'sh-def) (sexpr->sh-def-source payload-raw)]
      [(eq? kind 'shell-function)
       (unless (and (pair? payload-raw)
                    (eq? (car payload-raw) 'shell-function-source))
         (error 'sexpr->command-spec "bad shell-function payload: ~s" payload-raw))
       (shell-function-source (sexpr->ast (cadr payload-raw)))]
      [else (sexpr->value payload-raw)]))
  (command-spec name kind payload env-effect meta))

(define (command-ref->sexpr ref)
  `(command-ref
    (kind ,(command-ref-kind ref))
    (target ,(case (command-ref-kind ref)
               [(spec) (command-spec->sexpr (command-ref-target ref))]
               [else (command-ref-target ref)]))))

(define (sexpr->command-ref v)
  (unless (and (pair? v) (eq? (car v) 'command-ref))
    (error 'sexpr->command-ref "expected command-ref, got: ~s" v))
  (define fields (cdr v))
  (define (field key)
    (define entry (assoc key fields))
    (unless entry
      (error 'sexpr->command-ref "missing ~s in ~s" key v))
    (cadr entry))
  (define kind (field 'kind))
  (define target-raw (field 'target))
  (case kind
    [(def)
     (unless (symbol? target-raw)
       (error 'sexpr->command-ref "def target must be symbol: ~s" target-raw))
     (def-ref target-raw)]
    [(spec) (capture-ref (sexpr->command-spec target-raw))]
    [else (error 'sexpr->command-ref "unknown command-ref kind: ~s" kind)]))

;; ── config-env encode/decode ──────────────────────────────────────────

(define (map->sexpr h value-encoder)
  (for/list ([e (in-list (sorted-hash-entries h))])
    (list (car e) (value-encoder (cdr e)))))

(define (sexpr->hash-list v who)
  (unless (list? v)
    (error who "expected association list, got: ~s" v))
  (for ([entry (in-list v)])
    (unless (and (list? entry) (= (length entry) 2))
      (error who "malformed entry: ~s" entry)))
  v)

(define (config-env->sexpr cfg)
  (unless (config-env? cfg)
    (error 'config-env->sexpr "expected config-env, got: ~s" cfg))
  `(magicsh-config-env
    (version ,config-format-version)
    (command-defs
     ,(map->sexpr (config-env-command-defs cfg)
                  (λ (v)
                    (if (config-tombstone? v)
                        '(tombstone)
                        (command-spec->sexpr v)))))
    (shell-bindings
     ,(map->sexpr (config-env-shell-bindings cfg)
                  (λ (v)
                    (if (config-tombstone? v)
                        '(tombstone)
                        (command-ref->sexpr v)))))
    (vars ,(map->sexpr (config-env-var-table cfg)
                       value-or-tombstone->sexpr))
    (exports ,(map->sexpr (config-env-export-table cfg)
                          (λ (v)
                            (cond
                              [(config-tombstone? v) '(tombstone)]
                              [else v]))))
    (options ,(map->sexpr (config-env-option-table cfg)
                          value-or-tombstone->sexpr))
    (meta ,(value->sexpr (config-env-metadata cfg)))))

(define (sexpr->config-env data)
  (unless (and (pair? data) (eq? (car data) 'magicsh-config-env))
    (error 'sexpr->config-env "not a magicsh config-env: ~s" data))
  (define fields (cdr data))
  (define (field key)
    (define entry (assoc key fields))
    (unless entry
      (error 'sexpr->config-env "missing ~s in config data" key))
    (cadr entry))
  (define version (field 'version))
  (unless (equal? version config-format-version)
    (error 'sexpr->config-env "unsupported config version: ~s" version))
  (define defs
    (for/hash ([entry (in-list (sexpr->hash-list (field 'command-defs)
                                                 'sexpr->config-env))])
      (values (car entry)
              (let ([v (cadr entry)])
                (if (tombstone-sexpr? v)
                    tombstone
                    (sexpr->command-spec v))))))
  (define bindings
    (for/hash ([entry (in-list (sexpr->hash-list (field 'shell-bindings)
                                                 'sexpr->config-env))])
      (values (car entry)
              (let ([v (cadr entry)])
                (if (tombstone-sexpr? v)
                    tombstone
                    (sexpr->command-ref v))))))
  (define vars
    (for/hash ([entry (in-list (sexpr->hash-list (field 'vars)
                                                 'sexpr->config-env))])
      (values (car entry) (sexpr->value-or-tombstone (cadr entry)))))
  (define exports
    (for/hash ([entry (in-list (sexpr->hash-list (field 'exports)
                                                 'sexpr->config-env))])
      (values (car entry)
              (let ([v (cadr entry)])
                (cond
                  [(tombstone-sexpr? v) tombstone]
                  [(eq? v #t) #t]
                  [else (error 'sexpr->config-env
                               "invalid export entry: ~s" entry)])))))
  (define options
    (for/hash ([entry (in-list (sexpr->hash-list (field 'options)
                                                 'sexpr->config-env))])
      (values (car entry) (sexpr->value-or-tombstone (cadr entry)))))
  (define meta (sexpr->value (field 'meta)))
  (unless (hash? meta)
    (error 'sexpr->config-env "meta must decode to hash, got: ~s" meta))
  (config-env defs bindings vars exports options meta))

;; ── digest / equality ────────────────────────────────────────────────

(define (bytes->hex b)
  (define out (open-output-string))
  (for ([byte (in-bytes b)])
    (define s (number->string byte 16))
    (when (= (string-length s) 1) (write-string "0" out))
    (write-string s out))
  (get-output-string out))

(define (digest-sexpr data)
  (define out (open-output-bytes))
  (write data out)
  (bytes->hex (sha1-bytes (get-output-bytes out))))

(define (config-env-digest cfg)
  (digest-sexpr (config-env->sexpr cfg)))

(define (config-env=? a b)
  (equal? (config-env->sexpr a) (config-env->sexpr b)))

;; ── snapshots ─────────────────────────────────────────────────────────

(struct config-snapshot (version data digest) #:transparent)

(define (config-env-snapshot cfg)
  (define data (config-env->sexpr cfg))
  (config-snapshot current-config-snapshot-version data (digest-sexpr data)))

(define (config-env-from-snapshot snap)
  (unless (config-snapshot? snap)
    (error 'config-env-from-snapshot "expected config-snapshot, got: ~s" snap))
  (unless (equal? (config-snapshot-version snap) current-config-snapshot-version)
    (error 'config-env-from-snapshot
           "unsupported snapshot version: ~s"
           (config-snapshot-version snap)))
  (define data (config-snapshot-data snap))
  (define expected (config-snapshot-digest snap))
  (define actual (digest-sexpr data))
  (unless (equal? expected actual)
    (error 'config-env-from-snapshot
           "snapshot digest mismatch: expected ~a, got ~a"
           expected actual))
  (sexpr->config-env data))

(define (config-snapshot->sexpr snap)
  `(magicsh-config-snapshot
    (version ,(config-snapshot-version snap))
    (digest ,(config-snapshot-digest snap))
    (data ,(config-snapshot-data snap))))

(define (sexpr->config-snapshot sx)
  (unless (and (pair? sx) (eq? (car sx) 'magicsh-config-snapshot))
    (error 'sexpr->config-snapshot "not a config-snapshot: ~s" sx))
  (define fields (cdr sx))
  (define (field key)
    (define entry (assoc key fields))
    (unless entry
      (error 'sexpr->config-snapshot "missing ~s" key))
    (cadr entry))
  (config-snapshot (field 'version) (field 'data) (field 'digest)))
