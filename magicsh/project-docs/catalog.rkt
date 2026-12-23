#lang racket

;;; magicsh/project-docs/catalog.rkt - static project documentation catalog
;;;
;;; Pure data for everything magicsh itself defines: shell builtins, the
;;; s-expression/repl project API, env/snapshot helpers, and project topic
;;; pages (keys, docs, completion, startup config, ...).
;;;
;;; This catalog is intentionally independent from Racket syntax analysis and
;;; Racket library documentation lookup (racket/docs-source.rkt).  All text is
;;; English and shares the section headers from docs/text.rkt.

(require racket/list
         racket/string
         "../docs/text.rkt")

(provide
 builtin-doc-ids
 builtin-doc-lines
 repl-builtin-doc-lines
 project-topic-doc-lines
 project-api-names
 project-topic-names)

;; ── small line builders ───────────────────────────────────────────────

(define (as-lines v)
  (cond
    [(string? v) (string-split v "\n" #:trim? #f)]
    [(list? v) v]
    [else (list (format "~a" v))]))

(define (doc-sections name kind sections)
  (append
   (list name section-type kind)
   (append*
    (for/list ([s (in-list sections)])
      (cons (car s) (as-lines (cdr s)))))))

(define (builtin-doc name usage description [notes #f])
  (doc-sections
   name "builtin"
   (append
    (list (cons section-usage usage)
          (cons section-description description))
    (if notes (list (cons section-notes notes)) '()))))

(define (api-doc name signature description [notes #f] [kind "magicsh repl API"])
  (doc-sections
   name kind
   (append
    (list (cons section-signature signature)
          (cons section-description description))
    (if notes (list (cons section-notes notes)) '()))))

(define (topic-doc name description sections)
  (doc-sections
   name "project topic"
   (append (list (cons section-description description)) sections)))

;; ── shell builtins ────────────────────────────────────────────────────

(define builtin-docs
  (hash
   'echo
   (builtin-doc
    "echo" "echo [-n] [ARG...]"
    "Write ARG... joined by single spaces to standard output."
    "-n suppresses the trailing newline.")

   'pwd
   (builtin-doc
    "pwd" "pwd"
    "Print the current shell working directory from runtime-env.")

   'cd
   (builtin-doc
    "cd" "cd [DIR|-]"
    "Change the shell working directory in runtime-env only; config-env is untouched."
    (list "With no argument, use HOME."
          "With -, use OLDPWD."
          "The previous directory is stored in runtime-env for cd -."))

   'export
   (builtin-doc
    "export" "export [NAME[=VALUE]...]"
    "Mark variables as exported to child processes and save them in config-env."
    (list "With no arguments, list exported variables."
          "NAME=VALUE both assigns and exports the variable."
          "Exported variables participate in config snapshots."))

   'unset
   (builtin-doc
    "unset" "unset [-v|-f] [--] NAME..."
    "Remove a variable/export with a tombstone, or unbind a shell function with -f."
    (list "-v selects variables (the default)."
          "-f unbinds shell function definitions and bindings."
          "Tombstones mask inherited or earlier exported values."))

   'true
   (builtin-doc "true" "true" "Do nothing and return status 0.")

   'false
   (builtin-doc "false" "false" "Do nothing and return status 1.")

   (string->symbol ":")
   (builtin-doc ":" ": [ARG...]" "No-op command; returns status 0.")

   'test
   (builtin-doc
    "test" "test EXPR"
    "Evaluate file, string, integer and related test predicates; returns status 0 or 1."
    (list "Supports unary/binary operators and ! for negation."))

   (string->symbol "[")
   (builtin-doc
    "[" "[ EXPR ]"
    "Bracketed form of test; the final argument must be ].")

   'source
   (builtin-doc
    "source" "source FILE [ARG...]"
    "Execute FILE in the current shell session; configuration changes persist."
    (list "Positional arguments are available while sourcing FILE."))

   (string->symbol ".")
   (builtin-doc
    "." ". FILE [ARG...]"
    "Short form of source: execute FILE in the current shell session.")

   'eval
   (builtin-doc
    "eval" "eval [ARG...]"
    "Join arguments with spaces into shell source and execute it in the current session.")

   'set
   (builtin-doc
    "set" "set [OPTION...] [-- ARG...]"
    "Inspect or change runtime shell options and positional parameters."
    (list "With no arguments, print current shell variables."
          "Options: -a (allexport), -e (errexit), -u (nounset), -n (noexec),"
          "  -f (noglob), -C (noclobber), -x (xtrace), -o pipefail."
          "set -- ARG... replaces positional parameters; +X turns an option off."))

   'shift
   (builtin-doc
    "shift" "shift [N]"
    "Discard the first N positional parameters (default 1).")

   'break
   (builtin-doc
    "break" "break [N]"
    "Exit N enclosing loops (default 1).")

   'continue
   (builtin-doc
    "continue" "continue [N]"
    "Continue with the next iteration of N enclosing loops (default 1).")

   'return
   (builtin-doc
    "return" "return [STATUS]"
    "Return from the current shell function using STATUS (default: current $?).")

   'exit
   (builtin-doc
    "exit" "exit [STATUS]"
    "Exit the magicsh session with STATUS (default: current $?)."
    (list "Runs EXIT traps before leaving the session."))

   'exec
   (builtin-doc
    "exec" "exec [CMD [ARG...]]"
    "Without CMD, persist the current fd/redirection table; with CMD, replace the shell process image."
    (list "fd redirections such as exec >out and exec 3>file persist for later commands."))

   'command
   (builtin-doc
    "command" "command [-p] [-v|-V] [CMD [ARG...]]"
    "Run a command while bypassing shell functions, or report command resolution/type."
    (list "-v prints the resolved command location/name."
          "-V prints a verbose description of how CMD would be resolved."))

   'read
   (builtin-doc
    "read" "read [-r] [VAR...]"
    "Read one line from standard input, split it using IFS and assign VAR...; -r disables backslash escapes.")

   'getopts
   (builtin-doc
    "getopts" "getopts OPTSTRING VAR [ARG...]"
    "Parse short options from positional or explicit arguments and update VAR, OPTARG and OPTIND."
    (list "Supports option clusters, silent mode when OPTSTRING starts with :, and error reporting."))

   'umask
   (builtin-doc
    "umask" "umask [-S] [MODE]"
    "Show or set the file creation mask (octal or symbolic mode)."
    (list "The mask applies to redirection files and inherited child process permissions."))

   'readonly
   (builtin-doc
    "readonly" "readonly [NAME[=VALUE]...]"
    "List or mark variables as read-only; readonly metadata is stored in config-env and snapshots."
    (list "Assignment, unset, export, read and getopts respect read-only protection."))

   'times
   (builtin-doc
    "times" "times"
    "Print a two-line shell/child CPU timing summary.")

   'hash
   (builtin-doc
    "hash" "hash [-r] [NAME...]"
    "Record or display command PATH lookup results; -r clears the cache.")

   'printf
   (builtin-doc
    "printf" "printf FORMAT [ARG...]"
    "Write formatted output using printf-style formats, including escapes, width/precision and %b."
    (list "Repeats FORMAT until all ARG values are consumed."))

   'trap
   (builtin-doc
    "trap" "trap [ACTION] COND... | trap -l | trap -p"
    "List or set signal/EXIT traps."
    (list "EXIT traps run on normal script end, errexit, or explicit exit."
          "Signal traps are stored in runtime shell-state; only EXIT dispatch is implemented."))

   'alias
   (builtin-doc
    "alias" "alias [NAME[=VALUE]...]"
    "List or define shell aliases; a simple simple-command first word expands aliases before execution.")

   'unalias
   (builtin-doc
    "unalias" "unalias [-a] NAME..."
    "Remove aliases; -a clears all aliases.")

   'type
   (builtin-doc
    "type" "type [NAME...]"
    "Report how each NAME resolves: shell keyword, alias, builtin, shell function or external path."
    (list "Returns a non-zero status when any NAME cannot be resolved."))

   'help
   (builtin-doc
    "help" "help"
    "Print a concise overview of built-in commands.")

   'jobs
   (builtin-doc
    "jobs" "jobs"
    "List background jobs in the current session.")

   'fg
   (builtin-doc
    "fg" "fg [%JOB]"
    "Bring a background job to the foreground and continue it.")

   'bg
   (builtin-doc
    "bg" "bg [%JOB]"
    "Resume a stopped background job in the background.")

   'wait
   (builtin-doc
    "wait" "wait [JOB_OR_PID...]"
    "Wait for background jobs or PIDs to finish and return the resulting status.")

   'kill
   (builtin-doc
    "kill" "kill [-SIGNAL] PID|%JOB ..."
    "Send a signal to processes or jobs.")))

(define (builtin-doc-lines id)
  (hash-ref
   builtin-docs id
   (list (if (symbol? id) (symbol->string id) (format "~a" id))
         section-type
         "builtin"
         section-description
         "(no detailed documentation for this builtin)")))

;; ── s-expression / repl project API ───────────────────────────────────

(define repl-api-docs
  (hash
   ;; definitions and bindings
   "define-sh"
   (api-doc
    "define-sh" "(define-sh (name param ...) body ...)"
    (list "Define a repl-side command in config-env.command-defs, return a callable sh-def-value and bind the repl name."
          "Parameters may be plain symbols (positional strings) or typed declarations (name type #:aliases (...) #:default ...)."
          "Typed parameters default to option-style parsing: '-opt value', 'opt value' and '--opt=value' are accepted in pairs; '--' ends option parsing."
          "Types include string, integer, number, boolean, flag, path, (enum ...), (list T) and (maybe T)."
          "Keywords include #:aliases, #:short, #:long, #:default, #:required?, #:positional? and #:repeat?.")
    (list "(define greet"
          "  (define-sh (greet who) (sh-cmd \"echo\" (format \"hello ~a\" who))))"
          "(bind-shell-command \"greet\" greet)"))

   "bind-shell-command"
   (api-doc
    "bind-shell-command" "(bind-shell-command \"shell-name\" def-value)"
    "Bind a shell command name string to the sh-def-value returned by define-sh."
    (list "(bind-shell-command \"greet\" greet)"))

   "unbind-shell-command"
   (api-doc
    "unbind-shell-command" "(unbind-shell-command \"shell-name\")"
    "Unbind a shell command name with a tombstone so it no longer resolves in the shell.")

   ;; first-class shell computations
   "sh-cmd"
   (api-doc
    "sh-cmd" "(sh-cmd program arg ...)"
    "Build a lazy sh-comp that runs a shell command through the active session context; resolution happens at execution time."
    (list "(sh-cmd \"echo\" \"hello\")"))

   "sh-cmd*"
   (api-doc
    "sh-cmd*" "(sh-cmd* program arg ...)"
    "Like sh-cmd, but zero-argument procedures in ARG are called to produce the argument value at construction time.")

   "sh-seq"
   (api-doc
    "sh-seq" "(sh-seq comp ...)"
    "Run computations in sequence; the resulting status is the last computation's status.")

   "sh-and"
   (api-doc
    "sh-and" "(sh-and comp ...)"
    "Run computations left to right while each returns status 0, stopping at the first failure.")

   "sh-or"
   (api-doc
    "sh-or" "(sh-or comp ...)"
    "Run computations left to right until one returns status 0, stopping at the first success.")

   "sh-not"
   (api-doc
    "sh-not" "(sh-not comp)"
    "Negate a computation's status: 0 becomes 1 and non-zero becomes 0.")

   "sh-subshell"
   (api-doc
    "sh-subshell" "(sh-subshell comp)"
    "Run a computation in an isolated subshell-like context: config/runtime changes are discarded while status and effects are kept.")

   "sh-group"
   (api-doc
    "sh-group" "(sh-group comp)"
    "Group a computation without adding a subshell boundary (identity/normalize helper).")

   "sh-pipe"
   (api-doc
    "sh-pipe" "(sh-pipe comp ...)"
    "Connect computations as a pipeline: each stage's captured stdout feeds the next stage's stdin; status is the last stage's status.")

   "sh-bind"
   (api-doc
    "sh-bind" "(sh-bind comp fn)"
    "Run COMP, then call (fn status) to obtain the next computation to run in the updated context.")

   "sh-comp"
   (api-doc
    "sh-comp" "(sh-comp proc description)"
    "Shell computation value: a procedure taking sh-ctx and returning (values ctx' status), also callable as a procedure."
    (list "Use make-comp to construct a computation value."))

   "sh-comp?"
   (api-doc "sh-comp?" "(sh-comp? v)" "Return #t when v is a shell computation value.")

   "make-comp"
   (api-doc
    "make-comp" "(make-comp proc [description])"
    "Construct a sh-comp from a procedure (sh-ctx -> (values sh-ctx' status)); description is used by comp-display.")

   "normalize-comp"
   (api-doc
    "normalize-comp" "(normalize-comp spec)"
    "Coerce a sh-comp or procedure into a sh-comp; other values raise an error.")

   "run-comp"
   (api-doc
    "run-comp" "(run-comp comp ctx)"
    "Execute a computation over an explicit sh-ctx and return (values ctx' status).")

   "comp-seq"
   (api-doc "comp-seq" "(comp-seq comp ...)" "Internal constructor for sequential computation composition.")

   "comp-and"
   (api-doc "comp-and" "(comp-and comp ...)" "Internal constructor for && computation composition.")

   "comp-or"
   (api-doc "comp-or" "(comp-or comp ...)" "Internal constructor for || computation composition.")

   "comp-negate"
   (api-doc "comp-negate" "(comp-negate comp)" "Negate a computation's status.")

   "comp-subshell"
   (api-doc "comp-subshell" "(comp-subshell comp)" "Discard config/runtime changes made by comp while keeping status and effects.")

   "comp-pipe"
   (api-doc "comp-pipe" "(comp-pipe comp ...)" "Build a sequential pipeline computation from comp values.")

   "comp-display"
   (api-doc
    "comp-display" "(comp-display spec)"
    "Return a human-readable shell-like description of a computation, e.g. \"echo hi | grep h\".")

   ;; execution and shell parsing bridges
   "sh-run"
   (api-doc
    "sh-run" "(sh-run comp-or-source)"
    "Execute a computation or shell source string through the active session hook and synchronize config-env/runtime-env; returns the integer status."
    (list "(sh-run (sh-cmd \"echo\" \"hi\"))"))

   "sh-run/string"
   (api-doc
    "sh-run/string" "(sh-run/string comp-or-source)"
    "Like sh-run, but capture command stdout into a string and return that string.")

   "shell-parse"
   (api-doc
    "shell-parse" "(shell-parse source arg ...)"
    "Parse shell source into a lazy sh-comp; extra args substitute Racket format placeholders (~a, ...) in order."
    (list "Parsing is pure and never reads config-env/runtime-env; unsupported syntax fails at parse time."
          "(shell-parse \"ls -a | grep -- ~a\" pattern)"))

   "shell-parse-ast"
   (api-doc
    "shell-parse-ast" "(shell-parse-ast source)"
    "Parse shell source into the surface AST without reading any environment."
    (list "Useful for inspecting syntax; the result is plain serializable AST data."))

   ;; environment snapshot API
   "env"
   (api-doc
    "env" "(env config-env snapshot)"
    "Immutable environment snapshot value holding a pure config-env and its canonical config snapshot."
    (list "Most env-* operations accept either env or raw config-env and return env values."
          "See env-empty/env-default/env-current for constructors."))

   "env?"
   (api-doc "env?" "(env? v)" "Return #t when v is an env snapshot value.")

   "env-digest"
   (api-doc "env-digest" "(env-digest env)" "Return the SHA-1 snapshot digest string for an env/config-env.")

   "env=?"
   (api-doc "env=?" "(env=? a b)" "Return #t when two env/config-env values are equivalent.")

   "env-empty"
   (api-doc "env-empty" "(env-empty)" "Return an empty env snapshot.")

   "env-default"
   (api-doc "env-default" "(env-default)" "Return the default env snapshot (core builtins, bindings and external defaults).")

   "env-current"
   (api-doc "env-current" "(env-current)" "Return the current session config-env wrapped as an env snapshot.")

   "current-env"
   (api-doc "current-env" "(current-env)" "Alias for env-current.")

   "env-use"
   (api-doc
    "env-use" "(env-use env)"
    "Replace the current session config-env with env (snapshot semantics) and return the installed env.")

   "env-ref"
   (api-doc
    "env-ref" "(env-ref env category [key])"
    "Query one category of env: defs, bindings, vars, exports, options or meta."
    (list "With KEY, return that entry; without KEY, return the category table."
          "Category may be a symbol or string; env/category order may be swapped."))

   "env-ref-vars"
   (api-doc "env-ref-vars" "(env-ref-vars env)" "Return an env slice containing only vars and exports.")

   "env-ref-repl-func"
   (api-doc "env-ref-repl-func" "(env-ref-repl-func env)" "Return an env slice containing only sh-def (repl command) definitions.")

   "env-ref-shell-func"
   (api-doc "env-ref-shell-func" "(env-ref-shell-func env)" "Return an env slice containing shell bindings and non-sh-def definitions.")

   "env-ref-shell"
   (api-doc "env-ref-shell" "(env-ref-shell env)" "Return an env slice containing shell vars, exports, options and shell functions/bindings.")

   "env-add"
   (api-doc
    "env-add" "(env-add env1 env2 ...)"
    "Right-biased overlay of two or more env snapshots (later env wins); overrides are reported to stderr."
    (list "(env-add env1 env2 env3)"))

   "env-merge"
   (api-doc "env-merge" "(env-merge env ...)" "Overlay zero or more env snapshots; 0 -> env-empty, 1 -> that env.")

   "env-overlay"
   (api-doc "env-overlay" "(env-overlay env ...)" "Alias for env-merge.")

   "env-sub"
   (api-doc
    "env-sub" "(env-sub env category key ...)"
    "Remove category entries from env using tombstone/unbind/unset semantics and return a new env."
    (list "For meta, env-sub with no keys clears all metadata."))

   "env-load"
   (api-doc
    "env-load" "(env-load path)"
    "Load and validate a saved env snapshot from PATH (checks the snapshot digest) and return an env value.")

   "load-env"
   (api-doc "load-env" "(load-env path)" "Alias for env-load.")

   "env-save"
   (api-doc
    "env-save" "(env-save env path) or (env-save path)"
    "Write an env snapshot to PATH; with only PATH, save the current session env.")

   "save-env"
   (api-doc "save-env" "(save-env env path)" "Alias for env-save.")

   "env-set-var"
   (api-doc "env-set-var" "(env-set-var env name value)" "Return a new env with variable NAME set to VALUE.")

   "env-unset-var"
   (api-doc "env-unset-var" "(env-unset-var env name)" "Return a new env with variable NAME removed via tombstone.")

   "env-set-exported"
   (api-doc "env-set-exported" "(env-set-exported env name exported?)" "Set or clear the export flag for variable NAME.")

   "env-set-exported-var"
   (api-doc "env-set-exported-var" "(env-set-exported-var env name value)" "Set NAME to VALUE and mark it exported.")

   "env-unexport"
   (api-doc "env-unexport" "(env-unexport env name)" "Clear the export flag for NAME.")

   "env-define-sh"
   (api-doc
    "env-define-sh" "(env-define-sh env (name param ...) body ...)"
    "Return a new env with a sh-def command definition added (pure env version of define-sh).")

   "env-set-def"
   (api-doc "env-set-def" "(env-set-def env key spec)" "Return a new env with command definition KEY set to command-spec SPEC.")

   "env-remove-def"
   (api-doc "env-remove-def" "(env-remove-def env key)" "Return a new env with command definition KEY removed.")

   "env-bind-shell-command"
   (api-doc
    "env-bind-shell-command" "(env-bind-shell-command env \"name\" target)"
    "Return a new env binding shell command name to a definition key or captured command-spec.")

   "env-bind"
   (api-doc "env-bind" "(env-bind env \"name\" target)" "Alias for env-bind-shell-command.")

   "env-unbind-shell-command"
   (api-doc "env-unbind-shell-command" "(env-unbind-shell-command env \"name\")" "Return a new env with shell command name unbound.")

   "env-set-option"
   (api-doc "env-set-option" "(env-set-option env key value)" "Return a new env with shell option KEY set to VALUE.")

   "env-unset-option"
   (api-doc "env-unset-option" "(env-unset-option env key)" "Return a new env with shell option KEY removed.")

   "env-set-meta"
   (api-doc "env-set-meta" "(env-set-meta env hash)" "Return a new env with metadata replaced by HASH.")

   "env-print"
   (api-doc
    "env-print" "(env-print [target] [port] #:color? ... #:sections ... #:all? ...)"
    "Print an env snapshot or current session with readable, optionally colored sections."
    (list "Sections: vars, exp, opt, repl, shell, bind, meta, runtime, inherited, extra, racket."
          "Options include #:color? ('auto/#t/#f), #:sections, #:all?, #:max-width and #:max-entries."
          "Without target, prints the current session (config-env + runtime-env + racket-context)."))

   "print-env"
   (api-doc "print-env" "(print-env ...)" "Alias for env-print.")

   "env->lines"
   (api-doc
    "env->lines" "(env->lines [target] #:sections ... #:all? ... #:max-width ... #:max-entries ...)"
    "Return env-print output as a list of plain-text lines without color escapes.")

   ;; project data predicates
   "command-ref?"
   (api-doc "command-ref?" "(command-ref? v)" "Return #t when v is a command-ref (def-ref/capture-ref reference).")

   "command-spec?"
   (api-doc "command-spec?" "(command-spec? v)" "Return #t when v is a serializable command-spec value.")

   "config-env?"
   (api-doc "config-env?" "(config-env? v)" "Return #t when v is a config-env value.")

   "runtime-env?"
   (api-doc "runtime-env?" "(runtime-env? v)" "Return #t when v is a runtime-env value.")

   ;; config-env construction / query API exposed to repl expressions
   "config-env-define-sh"
   (api-doc
    "config-env-define-sh" "(config-env-define-sh cfg (name param ...) body ...)"
    "Pure config-env operation that adds a sh-def command definition without binding a shell name.")

   "config-env-bind-shell-command"
   (api-doc
    "config-env-bind-shell-command" "(config-env-bind-shell-command cfg \"name\" target)"
    "Pure config-env operation that binds a shell command name to a definition key or captured spec.")

   "config-env-unbind-shell-command"
   (api-doc
    "config-env-unbind-shell-command" "(config-env-unbind-shell-command cfg \"name\")"
    "Pure config-env operation that removes a shell binding with a tombstone.")

   "config-env-command-spec"
   (api-doc
    "config-env-command-spec" "(config-env-command-spec cfg name)"
    "Resolve shell command NAME to its active command-spec, or #f when unbound/missing.")

   "config-env-def"
   (api-doc "config-env-def" "(config-env-def cfg key)" "Return the active command definition for symbol KEY, or #f.")

   "config-env-binding"
   (api-doc "config-env-binding" "(config-env-binding cfg name)" "Return the active shell binding entry for NAME, or #f.")

   "config-env-var"
   (api-doc "config-env-var" "(config-env-var cfg name [default])" "Return variable NAME from config-env, or DEFAULT/#f.")

   "config-env-set-var"
   (api-doc "config-env-set-var" "(config-env-set-var cfg name value)" "Return a new config-env with variable NAME set to VALUE.")

   "config-env-unset-var"
   (api-doc "config-env-unset-var" "(config-env-unset-var cfg name)" "Return a new config-env with variable NAME removed via tombstone.")

   "config-env-set-exported-var"
   (api-doc "config-env-set-exported-var" "(config-env-set-exported-var cfg name value)" "Return a new config-env with NAME set to VALUE and exported.")

   "config-env-unexport"
   (api-doc "config-env-unexport" "(config-env-unexport cfg name)" "Return a new config-env with NAME unexported.")

   "config-env-set-option"
   (api-doc "config-env-set-option" "(config-env-set-option cfg key value)" "Return a new config-env with option KEY set to VALUE.")

   "config-env-snapshot"
   (api-doc "config-env-snapshot" "(config-env-snapshot cfg)" "Return the canonical config-snapshot (version/data/digest) for cfg.")

   "config-env-from-snapshot"
   (api-doc "config-env-from-snapshot" "(config-env-from-snapshot snapshot)" "Restore a config-env from a validated config-snapshot value.")

   "config-env=?"
   (api-doc "config-env=?" "(config-env=? a b)" "Return #t when two config-env values are equivalent.")

   "config-env-digest"
   (api-doc "config-env-digest" "(config-env-digest cfg)" "Return the canonical SHA-1 digest string for cfg.")

   "config-env-overlay"
   (api-doc "config-env-overlay" "(config-env-overlay base overlay)" "Right-biased pure overlay of two config-env values.")

   "config-env-diff"
   (api-doc "config-env-diff" "(config-env-diff base target)" "Return the pure diff structure between two config-env values.")

   ;; sh-def-value handle from repl/api + repl/value
   "sh-def-value"
   (api-doc
    "sh-def-value" "(sh-def-value name spec proc)"
    "Callable definition handle returned by define-sh; stores the definition key, command-spec and compiled repl procedure."
    (list "Calling it with command arguments returns a lazy sh-comp, so (sh-run (greet \"world\")) works."))

   "sh-def-value?"
   (api-doc "sh-def-value?" "(sh-def-value? v)" "Return #t when v is a sh-def-value returned by define-sh.")))

(define (repl-builtin-doc-lines name)
  (hash-ref repl-api-docs name #f))

(define (project-api-names)
  (sort (hash-keys repl-api-docs) string<?))

;; ── project topic docs ────────────────────────────────────────────────

(define topic-docs
  (hash
   "magicsh"
   (topic-doc
    "magicsh"
    "Interactive POSIX-subset shell plus programmable s-expression repl in a self-drawn TUI."
    (list (cons section-keybindings
                (list "C-t       toggle shell/repl input mode"
                      "C-x d     query docs for the word/prefix at the cursor"
                      "C-d       toggle the docs window"
                      "C-o       open/focus completion"
                      "C-w d     close the focused or topmost bottom window"
                      "C-up/down cycle focus between input and bottom windows"
                      "C-g       close the docs window / clear notices"
                      "Enter     submit; M-Enter insert newline"))
          (cons section-notes
                (list "Project docs are looked up by the project documentation source (magicsh/project-docs/),"
                      "separately from Racket library documentation and man(1) pages."
                      "Try: magicsh-keys, magicsh-docs, magicsh-completion, magicsh-notices,"
                      "magicsh-startup, magicsh-syntax, magicsh-env, magicsh-repl, define-sh, env-add, type."))))

   "magicsh-keys"
   (topic-doc
    "magicsh-keys"
    "Default editor and UI key bindings."
    (list (cons section-keybindings
                (list "Enter             submit input"
                      "M-Enter           insert newline"
                      "Tab               insert two spaces (or open shell completion when closed)"
                      "Up / Down         cursor motion; history recall on first/last line"
                      "C-a / C-e         home / end"
                      "C-b / C-f         left / right"
                      "C-d               toggle docs window (window-independent UI command)"
                      "C-k / C-u         kill to end / kill to start"
                      "C-w               delete word backward; C-w d closes a bottom window"
                      "M-b / M-f         word left / right"
                      "C-left / C-right  word navigation; docs history prev/next when docs focused"
                      "C-home / C-end    document start / end"
                      "M-d / C-delete    delete word forward"
                      "C-t               toggle shell/repl input mode"
                      "C-l               clear notices (toggle-lock when docs focused)"
                      "C-o               open and focus completion"
                      "C-up / C-down     cycle focus input <-> bottom windows"
                      "Esc / C-g         cancel input; close docs/notices when focused"
                      "C-p / C-n         docs history prev/next when docs focused"))))

   "magicsh-docs"
   (topic-doc
    "magicsh-docs"
    "The docs bottom window: project docs, Racket library docs and man(1) pages."
    (list (cons section-keybindings
                (list "C-d        toggle docs window"
                      "C-x d      query docs for the input cursor word/prefix"
                      "C-up/down  focus docs / cycle focus"
                      "C-left/right or C-p/C-n  navigate docs history"
                      "C-l        toggle lock on the current history entry"
                      "C-g / Esc  close docs when focused (C-g also closes from input)"
                      "C-w d      generic close-window"))
          (cons section-notes
                (list "Local project docs (builtins, define-sh/sh-def, shell functions, aliases,"
                      "compositions, repl API and project topics) complete synchronously."
                      "Racket local definitions and library docs use the separate Racket docs source."
                      "External commands use asynchronous man(1) lookup in the docs helper process."))))

   "magicsh-completion"
   (topic-doc
    "magicsh-completion"
    "Functional completion providers for shell and repl input."
    (list (cons section-notes
                (list "Shell input: Tab opens command/variable/file completion (no auto-popup)."
                      "Repl input: 600 ms debounced auto-completion while typing."
                      "The typed prefix is always the first candidate, so accepting it keeps input unchanged."
                      "Completion follows the docs window in 'follow mode' while docs is already open."
                      "C-o opens/focuses completion; Up/Down/Tab/Enter/Esc/C-g drive the menu."))))

   "magicsh-notices"
   (topic-doc
    "magicsh-notices"
    "Notices / error bottom window."
    (list (cons section-notes
                (list "Hidden until at least one notice/error line exists."
                      "Shows up to 6 newest lines; error/warning lines use the error face."
                      "Job Done/Stopped notifications and uncaught internal exceptions appear here."
                      "Ordinary shell/repl stderr goes directly to the terminal and is not mirrored."
                      "C-l clears notices; C-g/Esc/C-w d close the notices window."))))

   "magicsh-startup"
   (topic-doc
    "magicsh-startup"
    "Startup configuration files loaded before the TUI starts."
    (list (cons section-description
                (list "~/.config/magic/config   shell source, executed first via run-source"
                      "~/.config/magic/r-config repl source, evaluated second via the full repl evaluator"))
          (cons section-notes
                (list "Shell config: exports, aliases, cd, shell functions/bindings."
                      "Repl config: define-sh, bind-shell-command, require, Racket defines,"
                      "  and env snapshot APIs such as (env-use (load-env PATH))."
                      "Missing files are skipped; errors are reported to stderr and startup continues."
                      "Both files only modify the session; process cwd/env remain untouched."))))

   "magicsh-syntax"
   (topic-doc
    "magicsh-syntax"
    "Shell syntax subset implemented by magicsh."
    (list (cons section-description
                (list "Lexing/parsing: quotes, escapes, line continuation, pipes, ; & && ||,"
                      "  redirections < > >> <> >| << <<-, arbitrary fd redirections,"
                      "  { }, ( ), if, for, while/until, case, function definitions, !, &."
                      "Expansion: parameters (:- := :? :+ - = ? + # ## % %% etc.), ${#var},"
                      "  ${var:off:len}, $(...), backticks, $((...)), IFS splitting, \"$@\"/\"$*\","
                      "  glob and tilde expansion."
                      "Builtins: : . break continue eval exec exit export readonly return set shift"
                      "  times trap unset cd pwd echo printf test/[ read getopts umask command type"
                      "  hash alias/unalias jobs/fg/bg/wait/kill true/false help."))
          (cons section-notes
                (list "No runtime dialect/profile switch: parser accepts the implemented subset only."
                      "Explicit non-goals: arrays, [[ ]], process substitution, coproc, local,"
                      "  full alias expansion, signal trap dispatch, brace expansion, select/time."
                      "Use shell-parse / shell-parse-ast to bridge shell syntax into repl code."))))

   "magicsh-env"
   (topic-doc
    "magicsh-env"
    "Configuration and runtime environment model."
    (list (cons section-description
                (list "config-env: pure, snapshot-able shell configuration:"
                      "  command-defs, shell-bindings, vars, exports, options, metadata, tombstones."
                      "runtime-env: per-session state not in snapshots:"
                      "  cwd, previous-cwd, inherited env, $?, positional args, shell-state, host extra."
                      "racket-context: Racket namespace, requires, local defines, session compile cache."))
          (cons section-notes
                (list "Only configuration operations produce a new config-env."
                      "cd changes runtime-env only; export/unset change config-env only."
                      "define-sh writes command-defs; bind-shell-command writes shell-bindings."
                      "Tombstones express explicit deletion/unbind/unset across overlays and snapshots."
                      "Use env-* helpers from repl expressions to inspect, compose, load or save envs."))))

   "magicsh-repl"
   (topic-doc
    "magicsh-repl"
    "Programmable s-expression repl mode."
    (list (cons section-description
                (list "Switch input mode with C-t or type an s-expression; balanced input submits."
                      "Top-level (require ...) records module dependencies in racket-context."
                      "define-sh defines commands in config-env; bind-shell-command exposes shell names."
                      "Ordinary Racket define/require do not dirty config-env or runtime-env snapshots."
                      "(sh-run comp) executes through the session boundary and threads env updates."
                      "Use (env-print) / (env->lines) to inspect the current session or an env snapshot."))
          (cons section-notes
                (list "Docs for project API names resolve locally from project-docs."
                      "Other identifiers resolve local Racket definitions first, then Racket library docs"
                      "  with setup/xref + blueboxes + local HTML fallback in the docs helper."))))))

(define (project-topic-doc-lines name)
  (hash-ref topic-docs name #f))

(define (project-topic-names)
  (sort (hash-keys topic-docs) string<?))

;; ── exported metadata ─────────────────────────────────────────────────

(define (builtin-doc-ids)
  (sort (map (λ (k) (if (symbol? k) (symbol->string k) k))
             (hash-keys builtin-docs))
        string<?))
