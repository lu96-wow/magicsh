#lang racket

;;; magicsh/env/command-spec.rkt
;;;
;;; Serializable command descriptions shared by config-env, snapshots and the
;;; executor.  A command-spec describes *how to rebuild* a command; it never
;;; contains compiled closures.  Closures live in the session-side compile
;;; cache keyed by the spec and the current racket-context.

(provide
 (struct-out command-spec)
 (struct-out sh-def-source)
 (struct-out command-ref)
 (struct-out shell-function-source)

 command-kind? env-effect?
 make-builtin-spec make-external-spec make-sh-def-spec
 make-shell-function-spec
 make-alias-spec make-composition-spec
 command-doc-meta-key command-doc? command-spec-doc
 command-spec-with-meta command-spec-with-doc
 command-spec-set-doc
 def-ref capture-ref)

;; name        : string or symbol (internal/display name)
;; kind        : 'builtin | 'external | 'sh-def | 'shell-function
;;               | 'alias | 'composition
;; payload     : serializable, kind-specific
;;               builtin     -> builtin-id symbol
;;               external    -> program string
;;               sh-def      -> sh-def-source
;;               shell-function -> shell-function-source (parsed command AST)
;;               alias       -> target symbol/command-ref description
;;               composition -> list/sexpr describing components
;; env-effect  : 'none | 'runtime | 'config-var | 'config-def
;;               | 'config-binding | 'both
;; meta        : hash of serializable provenance/doc data
(struct command-spec (name kind payload env-effect meta) #:transparent)

;; Source form of an s-expression shell command definition.
;; Kept as data so it can be serialized; it is compiled lazily in the current
;; racket-context, never stored as a closure in config-env.
(struct sh-def-source (name params body) #:transparent)

;; Parsed shell-syntax function body.  The AST is serializable, so shell
;; functions can live in config-env/snapshots while their compiled computation
;; stays in the session cache.
(struct shell-function-source (body) #:transparent)

;; A shell binding points at a command definition rather than a closure.
;;   kind = 'def  : target is a symbol key in config-env.command-defs;
;;                  redefining that key is followed by the binding.
;;   kind = 'spec : target is a captured command-spec; stable old version.
(struct command-ref (kind target) #:transparent)

(define (command-kind? k)
  (memq k '(builtin external sh-def shell-function alias composition)))

(define (env-effect? e)
  (memq e '(none runtime config-var config-def config-binding both)))

(define (check-meta who meta)
  (unless (hash? meta)
    (error who "meta must be a hash, got: ~s" meta))
  meta)

;; ── command documentation metadata ───────────────────────────────────
;;
;; User-authored command docs live in command-spec.meta under 'doc so they
;; travel with the definition through config-env values, overlays, diffs and
;; snapshots.  Accepted doc values are deliberately plain serializable data:
;;   * a string (split into lines by the docs renderer),
;;   * a list of strings (lines),
;;   * a hash with optional fields such as 'summary/'description/'text,
;;     'usage, 'signature, 'examples, 'notes and 'see-also.
;; Setting a doc to #f removes the 'doc entry.
(define command-doc-meta-key 'doc)
(define doc-not-supplied (gensym 'doc-not-supplied))

(define (command-doc? v)
  (or (string? v)
      (and (list? v) (andmap string? v))
      (hash? v)))

(define (check-doc who doc)
  (unless (or (not doc) (command-doc? doc))
    (error who
           "doc must be a string, list of strings, hash, or #f; got: ~s"
           doc))
  doc)

(define (meta-with-doc who meta doc)
  (check-doc who doc)
  (define m (check-meta who meta))
  (if doc
      (hash-set m command-doc-meta-key doc)
      (hash-remove m command-doc-meta-key)))

(define (command-spec-doc spec)
  (unless (command-spec? spec)
    (error 'command-spec-doc "expected command-spec, got: ~s" spec))
  (hash-ref (command-spec-meta spec) command-doc-meta-key #f))

(define (command-spec-with-meta spec meta)
  (unless (command-spec? spec)
    (error 'command-spec-with-meta "expected command-spec, got: ~s" spec))
  (struct-copy command-spec spec
               [meta (check-meta 'command-spec-with-meta meta)]))

(define (command-spec-with-doc spec doc)
  (unless (command-spec? spec)
    (error 'command-spec-with-doc "expected command-spec, got: ~s" spec))
  (struct-copy command-spec spec
               [meta (meta-with-doc 'command-spec-with-doc
                                    (command-spec-meta spec)
                                    doc)]))

(define command-spec-set-doc command-spec-with-doc)

(define (apply-optional-doc who meta doc)
  (if (eq? doc doc-not-supplied)
      (check-meta who meta)
      (meta-with-doc who meta doc)))

(define (make-builtin-spec id
                           [name (symbol->string id)]
                           #:env-effect [env-effect 'none]
                           #:meta [meta (hash)]
                           #:doc [doc doc-not-supplied])
  (unless (symbol? id)
    (error 'make-builtin-spec "builtin id must be a symbol, got: ~s" id))
  (unless (env-effect? env-effect)
    (error 'make-builtin-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'builtin id env-effect
                (apply-optional-doc 'make-builtin-spec meta doc)))

(define (make-external-spec program
                            [name program]
                            #:env-effect [env-effect 'none]
                            #:meta [meta (hash)]
                            #:doc [doc doc-not-supplied])
  (unless (string? program)
    (error 'make-external-spec "program must be a string, got: ~s" program))
  (unless (env-effect? env-effect)
    (error 'make-external-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'external program env-effect
                (apply-optional-doc 'make-external-spec meta doc)))

(define (make-sh-def-spec source
                          #:env-effect [env-effect 'none]
                          #:meta [meta (hash)]
                          #:doc [doc doc-not-supplied])
  (unless (sh-def-source? source)
    (error 'make-sh-def-spec "expected sh-def-source, got: ~s" source))
  (unless (env-effect? env-effect)
    (error 'make-sh-def-spec "invalid env-effect: ~s" env-effect))
  (command-spec (sh-def-source-name source) 'sh-def source env-effect
                (apply-optional-doc 'make-sh-def-spec meta doc)))

(define (make-shell-function-spec name body
                                  #:env-effect [env-effect 'none]
                                  #:meta [meta (hash)]
                                  #:doc [doc doc-not-supplied])
  (unless (env-effect? env-effect)
    (error 'make-shell-function-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'shell-function (shell-function-source body)
                env-effect
                (apply-optional-doc 'make-shell-function-spec meta doc)))

(define (make-alias-spec name target
                         #:env-effect [env-effect 'none]
                         #:meta [meta (hash)]
                         #:doc [doc doc-not-supplied])
  (unless (env-effect? env-effect)
    (error 'make-alias-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'alias target env-effect
                (apply-optional-doc 'make-alias-spec meta doc)))

(define (make-composition-spec name description
                               #:env-effect [env-effect 'none]
                               #:meta [meta (hash)]
                               #:doc [doc doc-not-supplied])
  (unless (env-effect? env-effect)
    (error 'make-composition-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'composition description env-effect
                (apply-optional-doc 'make-composition-spec meta doc)))

(define (def-ref key)
  (unless (symbol? key)
    (error 'def-ref "definition key must be a symbol, got: ~s" key))
  (command-ref 'def key))

(define (capture-ref spec)
  (unless (command-spec? spec)
    (error 'capture-ref "expected command-spec, got: ~s" spec))
  (command-ref 'spec spec))
