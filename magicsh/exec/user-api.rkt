#lang racket

;;; magicsh/exec/user-api.rkt
;;;
;;; Curated user-facing s-expression API installed into the REPL session
;;; namespace.  `exec/api.rkt` remains the internal aggregate used by host
;;; tests/embedders and the compiler host; this module exposes the stable
;;; surface intended for boot-r and interactive s-expression code without
;;; leaking raw table accessors / struct internals.

(require "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/snapshot.rkt"
         "../env/diff.rkt"
         "../env/runtime.rkt"
         "../syntax/quote.rkt"
         "computation.rkt"
         "env-ops.rkt"
         "forms.rkt"
         "inspect.rkt"
         "parse.rkt"
         "run.rkt")

(provide
 ;; ── command specs and definitions ────────────────────────────────────
 command-kind? env-effect?
 command-spec? command-spec-name command-spec-kind command-spec-payload
 command-spec-env-effect command-spec-meta
 command-doc-meta-key command-doc? command-spec-doc
 command-spec-with-meta command-spec-with-doc command-spec-set-doc
 command-ref? command-ref-kind command-ref-target
 sh-def-source? sh-def-source-name sh-def-source-params sh-def-source-body
 shell-function-source? shell-function-source-body
 make-builtin-spec make-external-spec make-sh-def-spec
 make-shell-function-spec make-alias-spec make-composition-spec
 def-ref capture-ref

 ;; ── config-env (curated pure operations) ─────────────────────────────
 config-env? empty-config-env
 config-env-def config-env-has-def? config-env-def-keys config-env-defs
 config-env-binding config-env-has-binding?
 config-env-binding-keys config-env-bindings
 config-env-command-spec config-env-resolve-ref
 config-env-var config-env-var-keys config-env-vars
 config-env-has-var?
 config-env-exported? config-env-exports
 config-env-set-var config-env-unset-var
 config-env-set-exported config-env-set-exported-var config-env-unexport
 config-env-define-sh config-env-set-def config-env-remove-def
 config-env-command-doc config-env-set-command-doc
 config-env-set-def-doc config-env-set-doc config-env-with-command-doc
 config-env-bind-shell-command config-env-unbind-shell-command
 config-env-bind
 config-env-option config-env-options
 config-env-set-option config-env-unset-option
 config-env-meta config-env-with-meta
 config-env-readonly? config-env-readonly-vars config-env-set-readonly-var
 config-env-overlay config-env=?
 config-env-digest config-env-diff
 config-diff? config-diff-empty? config-diff->sexpr
 config-diff-added-defs config-diff-removed-defs config-diff-changed-defs
 config-diff-added-bindings config-diff-removed-bindings
 config-diff-changed-bindings
 config-diff-added-vars config-diff-removed-vars config-diff-changed-vars
 config-diff-exports-changed config-diff-options-changed config-diff-meta-changed
 tombstone tombstone?
 config-env-snapshot config-env-from-snapshot
 config-snapshot? config-snapshot-version config-snapshot-data
 config-snapshot-digest current-config-snapshot-version

 ;; ── runtime-env (read/construct pure state) ──────────────────────────
 runtime-env? initial-runtime-env
 runtime-env-cwd runtime-env-previous-cwd runtime-env-inherited-env
 runtime-env-status runtime-env-args runtime-env-options
 runtime-env-shell-state runtime-env-shell-name runtime-env-interactive?
 runtime-env-umask runtime-env-last-bg-pid runtime-env-arg-ref
 runtime-env-extra runtime-env-with-cwd runtime-env-with-previous-cwd
 runtime-env-with-inherited-env runtime-env-with-status
 runtime-env-with-args runtime-env-with-shell-state
 runtime-env-with-options runtime-env-with-extra
 runtime-env-with-interactive runtime-env-with-shell-name
 runtime-env-with-last-bg-pid runtime-env-with-umask

 ;; ── env snapshot algebra ─────────────────────────────────────────────
 env? env-config env-snapshot
 env-digest env=? env-empty env-default env-current current-env env-use
 env-ref env-ref-vars env-ref-repl-func env-ref-shell-func env-ref-shell
 env-add env-merge env-overlay env-sub
 env-load load-env env-save save-env
 env-set-var env-unset-var
 env-set-exported env-set-exported-var env-unexport
 env-define-sh env-set-def env-remove-def
 env-command-doc env-set-command-doc env-set-def-doc env-set-doc
 env-bind-shell-command env-bind env-unbind-shell-command
 env-set-option env-unset-option env-set-meta

 ;; ── shell computations ───────────────────────────────────────────────
 sh-comp sh-comp? sh-comp-proc sh-comp-description
 make-comp normalize-comp run-comp
 racket-command-comp sh-bind
 comp-seq comp-and comp-or comp-negate comp-subshell comp-pipe
 comp-description
 sh-cmd sh-cmd* sh-seq sh-and sh-or sh-not sh-subshell sh-group sh-pipe
 comp-display
 sh-parse sh-parse-ast shell-parse shell-parse-ast sh-quote
 sh-run sh-run/string sh-run/capture

 ;; ── inspection ───────────────────────────────────────────────────────
 env-print print-env print-save-env env->lines)
