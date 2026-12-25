#lang racket

;;; magicsh/env/config.rkt
;;;
;;; config-env is the pure, snapshot-able shell configuration:
;;;   * command-defs    : symbol -> command-spec | tombstone
;;;   * shell-bindings  : string -> command-ref | tombstone
;;;   * vars            : string -> config-value | tombstone
;;;   * exports         : string -> #t | tombstone
;;;   * options         : symbol/string -> value | tombstone
;;;   * meta            : provenance / version / parent snapshot
;;;
;;; Tombstones live inside the maps so overlays and snapshots can express
;;; "explicitly removed from an earlier/default layer" without mutating the
;;; base config-env.
;;;
;;; Everything here is pure: operations return a new config-env and never touch
;;; cwd, inherited process env, Racket namespaces, or the shell host.

(require racket/list
         racket/string
         "command-spec.rkt"
         "arg-spec.rkt")

(provide
 (struct-out config-env)
 (struct-out config-tombstone)
 (struct-out readonly-error)
 tombstone tombstone?

 empty-config-env config-env?

 ;; command definitions (repl side)
 config-env-def config-env-def-entry config-env-has-def?
 config-env-def-keys config-env-defs
 config-env-set-def config-env-remove-def
 config-env-define-sh
 config-env-command-doc config-env-set-command-doc
 config-env-remove-command-doc

 ;; shell name bindings (shell side)
 config-env-binding config-env-binding-entry config-env-has-binding?
 config-env-binding-keys config-env-bindings
 config-env-bind-shell-command config-env-unbind-shell-command
 config-env-bind
 config-env-resolve-ref config-env-command-spec

 ;; variables / exports
 config-env-var config-env-var-entry config-env-has-var?
 config-env-var-keys config-env-vars
 config-env-set-var config-env-unset-var
 config-env-set-var-raw
 config-env-exported? config-env-exports config-env-export-entry
 config-env-set-exported config-env-unexport
 config-env-set-export-raw
 config-env-set-exported-var

 ;; options / meta
 config-env-option config-env-set-option config-env-unset-option
 config-env-options config-env-meta config-env-with-meta
 config-env-readonly-vars config-env-readonly?
 config-env-set-readonly-var
 config-env-overlay)

;; ── tombstones ────────────────────────────────────────────────────────

(struct config-tombstone () #:transparent)
(define tombstone (config-tombstone))
(define (tombstone? v) (config-tombstone? v))

;; ── config-env ────────────────────────────────────────────────────────

(struct config-env
  (command-defs shell-bindings var-table export-table option-table metadata)
  #:transparent)

(define empty-config-env
  (config-env (hash) (hash) (hash) (hash) (hash) (hash)))

;; A shell variable's readonly attribute lives in config metadata as a
;; canonical sorted list of variable names (serializable/snapshot-friendly).
(define readonly-vars-meta-key 'readonly-vars)

(struct readonly-error exn:fail (name) #:transparent)

(define (raise-readonly! name)
  (raise (readonly-error (format "~a: is read only" name)
                         (current-continuation-marks)
                         name)))

(define (config-env-readonly-vars cfg)
  (assert-config-env 'config-env-readonly-vars cfg)
  (define raw (hash-ref (config-env-metadata cfg) readonly-vars-meta-key '()))
  (if (list? raw) raw '()))

(define (config-env-readonly? cfg name)
  (assert-config-env 'config-env-readonly? cfg)
  (assert-name-string 'config-env-readonly? name)
  (and (member name (config-env-readonly-vars cfg)) #t))

(define (config-env-set-readonly-var cfg name)
  (assert-config-env 'config-env-set-readonly-var cfg)
  (assert-name-string 'config-env-set-readonly-var name)
  (define vars (sort (remove-duplicates
                      (cons name (config-env-readonly-vars cfg)))
                     string<?))
  (config-env-with-meta
   cfg
   (hash-set (config-env-metadata cfg) readonly-vars-meta-key vars)))

(define (active? v)
  (and v (not (tombstone? v))))

(define (assert-config-env who cfg)
  (unless (config-env? cfg)
    (error who "expected config-env, got: ~s" cfg))
  cfg)

(define (assert-name-string who name)
  (unless (and (string? name) (positive? (string-length name)))
    (error who "name must be a non-empty string, got: ~s" name))
  name)

(define (assert-symbol who sym)
  (unless (symbol? sym)
    (error who "key must be a symbol, got: ~s" sym))
  sym)

;; ── command definitions (repl side) ──────────────────────────────────

;; Active definition or #f (absent/tombstoned).
(define (config-env-def cfg key)
  (assert-config-env 'config-env-def cfg)
  (assert-symbol 'config-env-def key)
  (define v (hash-ref (config-env-command-defs cfg) key #f))
  (and (active? v) v))

;; Raw entry: command-spec, tombstone, or #f when never mentioned.
(define (config-env-def-entry cfg key)
  (assert-config-env 'config-env-def-entry cfg)
  (assert-symbol 'config-env-def-entry key)
  (hash-ref (config-env-command-defs cfg) key #f))

(define (config-env-has-def? cfg key)
  (and (config-env-def cfg key) #t))

;; Active definition keys, sorted.
(define (config-env-def-keys cfg)
  (assert-config-env 'config-env-def-keys cfg)
  (sort (for/list ([(k v) (in-hash (config-env-command-defs cfg))]
                   #:when (active? v))
          k)
        symbol<?))

(define (config-env-defs cfg)
  (for/hash ([k (in-list (config-env-def-keys cfg))])
    (values k (config-env-def cfg k))))

(define (config-env-set-def cfg key spec)
  (assert-config-env 'config-env-set-def cfg)
  (assert-symbol 'config-env-set-def key)
  (unless (command-spec? spec)
    (error 'config-env-set-def "expected command-spec, got: ~s" spec))
  (struct-copy config-env cfg
               [command-defs (hash-set (config-env-command-defs cfg) key spec)]))

(define (config-env-remove-def cfg key)
  (assert-config-env 'config-env-remove-def cfg)
  (assert-symbol 'config-env-remove-def key)
  (struct-copy config-env cfg
               [command-defs (hash-set (config-env-command-defs cfg)
                                       key tombstone)]))

(define (normalize-sh-header who header)
  (cond
    [(symbol? header) (values header '())]
    [(and (pair? header)
          (symbol? (car header))
          (andmap param-decl? (cdr header)))
     (values (car header) (cdr header))]
    [else
     (error who
            "header must be a symbol or (name param ...): ~s"
            header)]))

;; Pure config operation: define a s-expression command.
;; Only writes command-defs; shell-bindings are intentionally left untouched.
;;
;;   (config-env-define-sh cfg '(greet who) '(sh-cmd "echo" who))
(define (config-env-define-sh cfg header . body)
  (assert-config-env 'config-env-define-sh cfg)
  (unless (pair? body)
    (error 'config-env-define-sh "at least one body form is required"))
  (define-values (name params) (normalize-sh-header 'config-env-define-sh header))
  (define source (sh-def-source name params body))
  (define old-spec (config-env-def cfg name))
  (define old-doc (and old-spec (command-spec-doc old-spec)))
  (define base-spec (make-sh-def-spec source
                                      #:meta (hash 'defined-by 'define-sh)))
  ;; Redefining a command keeps its user-authored documentation unless the
  ;; user explicitly changes it with config-env-set-command-doc or removes it
  ;; with config-env-remove-command-doc.
  (define spec (if old-doc
                   (command-spec-with-doc base-spec old-doc)
                   base-spec))
  (config-env-set-def cfg name spec))

;; ── shell bindings (shell side) ───────────────────────────────────────

(define (config-env-binding cfg name)
  (assert-config-env 'config-env-binding cfg)
  (assert-name-string 'config-env-binding name)
  (define v (hash-ref (config-env-shell-bindings cfg) name #f))
  (and (active? v) v))

(define (config-env-binding-entry cfg name)
  (assert-config-env 'config-env-binding-entry cfg)
  (assert-name-string 'config-env-binding-entry name)
  (hash-ref (config-env-shell-bindings cfg) name #f))

(define (config-env-has-binding? cfg name)
  (and (config-env-binding cfg name) #t))

(define (config-env-binding-keys cfg)
  (assert-config-env 'config-env-binding-keys cfg)
  (sort (for/list ([(k v) (in-hash (config-env-shell-bindings cfg))]
                   #:when (active? v))
          k)
        string<?))

(define (config-env-bindings cfg)
  (for/hash ([k (in-list (config-env-binding-keys cfg))])
    (values k (config-env-binding cfg k))))

(define (normalize-command-target who target)
  (cond
    [(symbol? target) (def-ref target)]
    [(command-ref? target)
     (case (command-ref-kind target)
       [(def)
        (unless (symbol? (command-ref-target target))
          (error who "def command-ref target must be a symbol: ~s" target))]
       [(spec)
        (unless (command-spec? (command-ref-target target))
          (error who "spec command-ref target must be a command-spec: ~s" target))]
       [else (error who "unknown command-ref kind: ~s" target)])
     target]
    [(command-spec? target) (capture-ref target)]
    [else
     (error who
            "target must be a def symbol, command-ref, or command-spec: ~s"
            target)]))

;; Pure config operation: bind a shell string name to a definition/command.
;; Only writes shell-bindings.
(define (config-env-bind-shell-command cfg name target)
  (assert-config-env 'config-env-bind-shell-command cfg)
  (assert-name-string 'config-env-bind-shell-command name)
  (define ref (normalize-command-target 'config-env-bind-shell-command target))
  (struct-copy config-env cfg
               [shell-bindings
                (hash-set (config-env-shell-bindings cfg) name ref)]))

(define config-env-bind config-env-bind-shell-command)

(define (config-env-unbind-shell-command cfg name)
  (assert-config-env 'config-env-unbind-shell-command cfg)
  (assert-name-string 'config-env-unbind-shell-command name)
  (struct-copy config-env cfg
               [shell-bindings
                (hash-set (config-env-shell-bindings cfg) name tombstone)]))

(define (config-env-resolve-ref cfg ref)
  (assert-config-env 'config-env-resolve-ref cfg)
  (unless (command-ref? ref)
    (error 'config-env-resolve-ref "expected command-ref, got: ~s" ref))
  (case (command-ref-kind ref)
    [(def) (config-env-def cfg (command-ref-target ref))]
    [(spec) (command-ref-target ref)]
    [else (error 'config-env-resolve-ref "unknown command-ref: ~s" ref)]))

;; Resolve a shell command name through shell-bindings.  Returns command-spec
;; or #f when the name is unbound or points to a missing definition.
(define (config-env-command-spec cfg name)
  (define ref (config-env-binding cfg name))
  (and ref (config-env-resolve-ref cfg ref)))

;; ── command documentation stored in command-spec meta ─────────────────
;;
;; Documentation is just a string in command-spec.meta, not a global docs
;; registry.  Updating a doc returns a new config-env whose command-spec
;; carries the updated meta, so snapshots/overlays/env-use naturally switch
;; docs together with the commands they describe.
(define (check-doc-target who target)
  (unless (or (symbol? target) (string? target))
    (error who
           "target must be a definition symbol or shell command name string; got: ~s"
           target)))

;; Resolve the command-spec a doc target refers to without modifying config-env.
(define (doc-target-spec cfg target)
  (cond
    [(symbol? target) (config-env-def cfg target)]
    [else
     (or (config-env-command-spec cfg target)
         ;; Also accept a definition key spelled as a string when unbound.
         (config-env-def cfg (string->symbol target)))]))

(define (config-env-command-doc cfg target)
  (assert-config-env 'config-env-command-doc cfg)
  (check-doc-target 'config-env-command-doc target)
  (define spec (doc-target-spec cfg target))
  (and spec (command-spec-doc spec)))

;; Apply UPDATE (command-spec -> command-spec) to the target command.  For a
;; def-ref binding the definition is updated; for a capture-ref binding only
;; the captured spec in this config-env is updated.
(define (config-env-update-command-spec who cfg target update)
  (assert-config-env who cfg)
  (check-doc-target who target)
  (define (update-def key)
    (define spec (config-env-def cfg key))
    (unless spec
      (error who "no active command definition for key: ~s" key))
    (config-env-set-def cfg key (update spec)))
  (cond
    [(symbol? target)
     (update-def target)]
    [else
     (define ref (config-env-binding cfg target))
     (cond
       [ref
        (case (command-ref-kind ref)
          [(def) (update-def (command-ref-target ref))]
          [(spec)
           (define spec (command-ref-target ref))
           (struct-copy config-env cfg
                        [shell-bindings
                         (hash-set (config-env-shell-bindings cfg)
                                   target
                                   (capture-ref (update spec)))])]
          [else
           (error who "unsupported command-ref kind for ~s: ~s"
                  target (command-ref-kind ref))])]
       [else
        (define sym (string->symbol target))
        (cond
          [(config-env-def cfg sym) (update-def sym)]
          [else
           (error who
                  "no shell binding or command definition named: ~s"
                  target)])])]))

(define (config-env-set-command-doc cfg target doc)
  (config-env-update-command-spec
   'config-env-set-command-doc cfg target
   (λ (spec) (command-spec-with-doc spec doc))))

(define (config-env-remove-command-doc cfg target)
  (config-env-update-command-spec
   'config-env-remove-command-doc cfg target
   command-spec-without-doc))

;; ── variables / exports ───────────────────────────────────────────────

(define (config-env-var cfg name [default #f])
  (assert-config-env 'config-env-var cfg)
  (assert-name-string 'config-env-var name)
  (define v (hash-ref (config-env-var-table cfg) name default))
  (if (active? v) v default))

(define (config-env-var-entry cfg name)
  (assert-config-env 'config-env-var-entry cfg)
  (assert-name-string 'config-env-var-entry name)
  (hash-ref (config-env-var-table cfg) name #f))

(define (config-env-has-var? cfg name)
  (and (config-env-var cfg name) #t))

(define (config-env-var-keys cfg)
  (assert-config-env 'config-env-var-keys cfg)
  (sort (for/list ([(k v) (in-hash (config-env-var-table cfg))]
                   #:when (active? v))
          k)
        string<?))

(define (config-env-vars cfg)
  (for/hash ([k (in-list (config-env-var-keys cfg))])
    (values k (config-env-var cfg k))))

(define (config-env-set-var cfg name value)
  (assert-config-env 'config-env-set-var cfg)
  (assert-name-string 'config-env-set-var name)
  (when (tombstone? value)
    (error 'config-env-set-var "use config-env-unset-var for tombstone"))
  (when (config-env-readonly? cfg name)
    (raise-readonly! name))
  (struct-copy config-env cfg
               [var-table (hash-set (config-env-var-table cfg) name value)]))

(define (config-env-unset-var cfg name)
  (assert-config-env 'config-env-unset-var cfg)
  (assert-name-string 'config-env-unset-var name)
  (when (config-env-readonly? cfg name)
    (raise-readonly! name))
  (struct-copy config-env cfg
               [var-table (hash-set (config-env-var-table cfg) name tombstone)]
               [export-table (hash-set (config-env-export-table cfg) name tombstone)]))

(define (config-env-exported? cfg name)
  (assert-config-env 'config-env-exported? cfg)
  (assert-name-string 'config-env-exported? name)
  (eq? #t (hash-ref (config-env-export-table cfg) name #f)))

(define (config-env-exports cfg)
  (assert-config-env 'config-env-exports cfg)
  (sort (for/list ([(k v) (in-hash (config-env-export-table cfg))]
                   #:when (eq? v #t))
          k)
        string<?))

(define (config-env-export-entry cfg name)
  (assert-config-env 'config-env-export-entry cfg)
  (assert-name-string 'config-env-export-entry name)
  (hash-ref (config-env-export-table cfg) name #f))

;; Restore an exact raw entry: #f removes the key, tombstone preserves an
;; explicit deletion, otherwise the value is stored.  Used for temporary
;; prefix-assignment overlays that must leave no trace in config-env.
(define (config-env-set-var-raw cfg name entry)
  (assert-config-env 'config-env-set-var-raw cfg)
  (assert-name-string 'config-env-set-var-raw name)
  (define table (config-env-var-table cfg))
  (define table* (if (not entry) (hash-remove table name) (hash-set table name entry)))
  (struct-copy config-env cfg [var-table table*]))

(define (config-env-set-export-raw cfg name entry)
  (assert-config-env 'config-env-set-export-raw cfg)
  (assert-name-string 'config-env-set-export-raw name)
  (define table (config-env-export-table cfg))
  (define table* (if (not entry) (hash-remove table name) (hash-set table name entry)))
  (struct-copy config-env cfg [export-table table*]))

(define (config-env-set-exported cfg name exported?)
  (assert-config-env 'config-env-set-exported cfg)
  (assert-name-string 'config-env-set-exported name)
  (struct-copy config-env cfg
               [export-table (hash-set (config-env-export-table cfg)
                                  name
                                  (if exported? #t tombstone))]))

(define (config-env-unexport cfg name)
  (config-env-set-exported cfg name #f))

(define (config-env-set-exported-var cfg name value)
  (define cfg* (config-env-set-var cfg name value))
  (config-env-set-exported cfg* name #t))

;; ── options / meta ────────────────────────────────────────────────────

(define (config-env-option cfg key [default #f])
  (assert-config-env 'config-env-option cfg)
  (define v (hash-ref (config-env-option-table cfg) key default))
  (if (tombstone? v) default v))

(define (config-env-set-option cfg key value)
  (assert-config-env 'config-env-set-option cfg)
  (when (tombstone? value)
    (error 'config-env-set-option "use config-env-unset-option for tombstone"))
  (struct-copy config-env cfg
               [option-table (hash-set (config-env-option-table cfg) key value)]))

(define (config-env-unset-option cfg key)
  (assert-config-env 'config-env-unset-option cfg)
  (struct-copy config-env cfg
               [option-table (hash-set (config-env-option-table cfg) key tombstone)]))

(define (config-env-options cfg)
  (assert-config-env 'config-env-options cfg)
  (for/hash ([(k v) (in-hash (config-env-option-table cfg))]
             #:when (active? v))
    (values k v)))

(define (config-env-meta cfg)
  (assert-config-env 'config-env-meta cfg)
  (config-env-metadata cfg))

(define (config-env-with-meta cfg meta)
  (assert-config-env 'config-env-with-meta cfg)
  (unless (hash? meta)
    (error 'config-env-with-meta "meta must be a hash, got: ~s" meta))
  (struct-copy config-env cfg [metadata meta]))


;; ── overlay ───────────────────────────────────────────────────────────

(define (hash-overlay base overlay)
  (for/fold ([acc base]) ([(k v) (in-hash overlay)])
    (hash-set acc k v)))

(define (readonly-list-of meta)
  (define raw (hash-ref meta readonly-vars-meta-key '()))
  (if (list? raw) raw '()))

;; Metadata overlay is right-biased for ordinary keys, but readonly-vars is a
;; set attribute: combining config layers must preserve readonly declarations
;; from both sides instead of letting the overlay erase the base list.
(define (metadata-overlay base overlay)
  (define merged (hash-overlay base overlay))
  (cond
    [(or (hash-has-key? base readonly-vars-meta-key)
         (hash-has-key? overlay readonly-vars-meta-key))
     (hash-set merged readonly-vars-meta-key
               (sort (remove-duplicates
                      (append (readonly-list-of base)
                              (readonly-list-of overlay)))
                     string<?))]
    [else merged]))

;; Right-biased overlay: overlay entries (including tombstones) win; base is
;; never mutated.  readonly-vars metadata is merged additively.
(define (config-env-overlay base overlay)
  (assert-config-env 'config-env-overlay base)
  (assert-config-env 'config-env-overlay overlay)
  (config-env
   (hash-overlay (config-env-command-defs base)
                 (config-env-command-defs overlay))
   (hash-overlay (config-env-shell-bindings base)
                 (config-env-shell-bindings overlay))
   (hash-overlay (config-env-var-table base)
                 (config-env-var-table overlay))
   (hash-overlay (config-env-export-table base)
                 (config-env-export-table overlay))
   (hash-overlay (config-env-option-table base)
                 (config-env-option-table overlay))
   (metadata-overlay (config-env-metadata base)
                     (config-env-metadata overlay))))
