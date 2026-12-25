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
 command-spec-doc command-spec-with-doc command-spec-without-doc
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
;; A command's user-authored doc is simply a string stored in
;; command-spec.meta under 'doc, so it travels with the definition through
;; config-env values, overlays, diffs and snapshots.  The docs renderer splits
;; it on newlines; use command-spec-without-doc to remove it.
(define command-doc-meta-key 'doc)

(define (command-spec-doc spec)
  (unless (command-spec? spec)
    (error 'command-spec-doc "expected command-spec, got: ~s" spec))
  (hash-ref (command-spec-meta spec) command-doc-meta-key #f))

(define (command-spec-with-doc spec doc)
  (unless (command-spec? spec)
    (error 'command-spec-with-doc "expected command-spec, got: ~s" spec))
  (unless (string? doc)
    (error 'command-spec-with-doc "doc must be a string, got: ~s" doc))
  (check-meta 'command-spec-with-doc (command-spec-meta spec))
  (struct-copy command-spec spec
               [meta (hash-set (command-spec-meta spec)
                               command-doc-meta-key
                               doc)]))

(define (command-spec-without-doc spec)
  (unless (command-spec? spec)
    (error 'command-spec-without-doc "expected command-spec, got: ~s" spec))
  (check-meta 'command-spec-without-doc (command-spec-meta spec))
  (struct-copy command-spec spec
               [meta (hash-remove (command-spec-meta spec)
                                  command-doc-meta-key)]))

(define (make-builtin-spec id
                           [name (symbol->string id)]
                           #:env-effect [env-effect 'none]
                           #:meta [meta (hash)])
  (unless (symbol? id)
    (error 'make-builtin-spec "builtin id must be a symbol, got: ~s" id))
  (unless (env-effect? env-effect)
    (error 'make-builtin-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'builtin id env-effect (check-meta 'make-builtin-spec meta)))

(define (make-external-spec program
                            [name program]
                            #:env-effect [env-effect 'none]
                            #:meta [meta (hash)])
  (unless (string? program)
    (error 'make-external-spec "program must be a string, got: ~s" program))
  (unless (env-effect? env-effect)
    (error 'make-external-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'external program env-effect
                (check-meta 'make-external-spec meta)))

(define (make-sh-def-spec source
                          #:env-effect [env-effect 'none]
                          #:meta [meta (hash)])
  (unless (sh-def-source? source)
    (error 'make-sh-def-spec "expected sh-def-source, got: ~s" source))
  (unless (env-effect? env-effect)
    (error 'make-sh-def-spec "invalid env-effect: ~s" env-effect))
  (command-spec (sh-def-source-name source) 'sh-def source env-effect
                (check-meta 'make-sh-def-spec meta)))

(define (make-shell-function-spec name body
                                  #:env-effect [env-effect 'none]
                                  #:meta [meta (hash)])
  (unless (env-effect? env-effect)
    (error 'make-shell-function-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'shell-function (shell-function-source body)
                env-effect (check-meta 'make-shell-function-spec meta)))

(define (make-alias-spec name target
                         #:env-effect [env-effect 'none]
                         #:meta [meta (hash)])
  (unless (env-effect? env-effect)
    (error 'make-alias-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'alias target env-effect
                (check-meta 'make-alias-spec meta)))

(define (make-composition-spec name description
                               #:env-effect [env-effect 'none]
                               #:meta [meta (hash)])
  (unless (env-effect? env-effect)
    (error 'make-composition-spec "invalid env-effect: ~s" env-effect))
  (command-spec name 'composition description env-effect
                (check-meta 'make-composition-spec meta)))

(define (def-ref key)
  (unless (symbol? key)
    (error 'def-ref "definition key must be a symbol, got: ~s" key))
  (command-ref 'def key))

(define (capture-ref spec)
  (unless (command-spec? spec)
    (error 'capture-ref "expected command-spec, got: ~s" spec))
  (command-ref 'spec spec))
