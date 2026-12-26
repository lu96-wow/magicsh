#lang racket

;;; magicsh/project-docs/catalog.rkt - static project documentation catalog
;;;
;;; Pure data for everything magicsh itself defines: shell builtins, the
;;; s-expression/repl project API, env/snapshot helpers, and project topic
;;; pages (keys, docs, completion, startup scripts, ...).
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

(define (section-block header body)
  (cons header (as-lines body)))

(define (builtin-doc name usage description [notes #f]
                     #:examples [examples #f]
                     #:see-also [see-also #f])
  (append
   (list name section-usage)
   (as-lines usage)
   (list section-docs)
   (as-lines description)
   (if examples (section-block section-examples examples) '())
   (if notes (section-block section-notes notes) '())
   (if see-also (section-block section-see-also see-also) '())))

;; Racket-style API doc: name, Signature / Contract, Documentation, plus
;; optional Examples / Notes / See Also sections.
(define (api-doc name signature description [notes-pos #f]
                 #:notes [notes-kw #f]
                 #:examples [examples #f]
                 #:see-also [see-also #f])
  (define notes (or notes-kw notes-pos))
  (append
   (list name section-contract)
   (as-lines signature)
   (list section-docs)
   (as-lines description)
   (if examples (section-block section-examples examples) '())
   (if notes (section-block section-notes notes) '())
   (if see-also (section-block section-see-also see-also) '())))

(define (topic-doc name description sections)
  (append
   (list name section-docs)
   (as-lines description)
   (append*
    (for/list ([s (in-list sections)])
      (section-block (car s) (cdr s))))))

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
          "  -f (noglob), -C (noclobber), -x (xtrace), -o pipefail,"
          "  -o warn-overrides (default on; set +o warn-overrides disables override warnings)."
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
          "Signal traps HUP/INT/QUIT/TERM/USR1/USR2 dispatch at shell safe points via signalfd; EXIT runs at session exit. trap \"\" ignored signals are inherited by children; unsupported signals error."))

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
         section-docs
         "(no detailed documentation for this builtin)")))

;; ── s-expression / repl project API ───────────────────────────────────

(define repl-api-docs
  (hash
   ;; definitions and bindings
   "define-sh-lambda"
   (api-doc
    "define-sh-lambda"
    (list "(define-sh-lambda (name param ...) body ...)"
          "(define-sh-lambda name body ...)"
          "(define-sh-lambda name (lambda (params ...) body ...))")
    (list "Like define-sh, but the body is an ordinary Racket function whose return value is lifted into a shell computation automatically (no make-comp needed)."
          "Parameters use the same plain/typed declarations and option/positional binding as define-sh."
          "Redefining an existing definition name is allowed and warns unless #:override? #t or define-sh-lambda/override is used."
          "Return one of: a sh-comp or sh-ctx -> (values sh-ctx status) procedure; an exact integer exit status; a boolean (#t => 0, #f => 1); a string/bytes/char written to stdout as-is; void (status 0); or (values status output)."
          "Output values are written through the command io capability; do not rely on ambient display/printf ports, return output or a sh-comp instead.")
    #:examples
    (list "(define-sh-lambda (up (who string #:positional? #t))"
          "  (string-upcase who))"
          "(bind-shell-command \"up\" up)"
          ";; shell: up hello  => HELLO (status 0)"
          "(define-sh-lambda (check (n integer #:positional? #t))"
          "  (if (> n 0) 0 3))"
          "(bind-shell-command \"check\" check)"
          ";; shell: check 0   => status 3")
    #:notes (list "The definition is stored in config-env as sh-def source (not a closure) and survives snapshot/restore."
                  "For side effects or ctx access return a sh-comp such as (sh-cmd ...) or (make-comp ...).")
    #:see-also '("define-sh" "racket-command-comp" "make-comp" "bind-shell-command" "sh-cmd"))

   "define-sh"
   (api-doc
    "define-sh"
    (list "(define-sh (name param ...) body ...)"
          "(define-sh name body ...)"
          "(define-sh name (lambda (params ...) body ...))")
    (list "Define a repl-side command in config-env.command-defs, return a callable sh-def-value and bind the repl name."
          "NAME must be a Racket symbol; the body must evaluate to a shell computation (sh-comp), such as (sh-cmd ...), (sh-parse ...), or a sh-* combinator."
          "Literal body values (for example a string, number, or quoted datum) are rejected immediately with a hint; use define-sh-lambda when the body is a plain Racket function returning output or status."
          "Redefining an existing definition name is allowed and reports an override warning on stderr unless explicitly requested with #:override? #t or define-sh/override."
          "Parameters may be plain symbols (positional strings) or typed declarations (name type #:aliases (...) #:default ...)."
          "Typed parameters default to option-style parsing. Option aliases match literal argv tokens exactly: alias '-a' matches only '-a', alias '--alpha' matches only '--alpha' (or '--alpha=value'); no dash normalization is performed. '--' ends option parsing."
          "If no alias is declared, the parameter name is the literal alias (for example parameter 'limit' matches 'limit', not '--limit')."
          "Types include string, integer, number, boolean, flag, path, (enum ...), (list T) and (maybe T)."
          "Keywords include #:aliases, #:short, #:long, #:default, #:required?, #:positional? and #:repeat?.")
    #:examples
    (list "(define greet"
          "  (define-sh (greet (who string #:positional? #t))"
          "    (sh-cmd \"echo\" (format \"hello ~a\" who))))"
          "(bind-shell-command greet greet)"
          ";; shell: greet world"
          ";; => hello world")
    #:see-also
    '("bind-shell-command" "unbind-shell-command" "set-command-doc!"
      "sh-parse" "sh-quote" "sh-run" "magicsh-env" "magicsh-startup"))

   "set-command-doc!"
   (api-doc
    "set-command-doc!"
    (list "(set-command-doc! target doc)"
          "(set-command-doc! shell-name doc)")
    (list "Attach a simple documentation string to a command in the current session config-env."
          "TARGET may be a shell command name string, a definition symbol, or a sh-def-value returned by define-sh."
          "DOC is a string; newlines are preserved as separate documentation lines."
          "The string is stored in the command-spec meta inside config-env, so it follows env overlays, env-use, and save/load snapshots instead of living in a global docs registry."
          "For a capture-ref shell binding, only that captured command-spec is updated; a def-ref binding updates its definition and all bindings following it.")
    #:examples
    (list "(define greet (define-sh (greet who) (sh-cmd \"echo\" who)))"
          "(bind-shell-command \"greet\" greet)"
          "(set-command-doc! \"greet\" \"Print a greeting.\\nUsage: greet WHO\")"
          ";; C-x d on greet now shows the custom documentation")
    #:see-also '("remove-command-doc!" "define-sh" "env-set-command-doc"
                "config-env-set-command-doc" "command-spec-doc"
                "command-spec-with-doc"))

   "remove-command-doc!"
   (api-doc
    "remove-command-doc!"
    "(remove-command-doc! target)"
    "Remove the custom documentation string from a command in the current session config-env."
    (list "TARGET may be a shell command name string, a definition symbol, or a sh-def-value."
          "After removal the docs window falls back to generated documentation from the definition.")
    #:see-also '("set-command-doc!" "env-remove-command-doc"))

   "command-spec-doc"
   (api-doc
    "command-spec-doc"
    "(command-spec-doc spec)"
    "Return the user-authored documentation string stored in SPEC's meta, or #f when no custom doc is attached."
    #:see-also '("command-spec-with-doc" "set-command-doc!"))

   "command-spec-with-doc"
   (api-doc
    "command-spec-with-doc"
    "(command-spec-with-doc spec doc)"
    "Return a copy of command-spec SPEC with documentation string DOC stored in its serializable meta."
    #:examples
    (list "(define s (command-spec-with-doc (make-external-spec \"ls\")"
          "                              \"List directory contents.\"))"
          "(command-spec-doc s) ;; => \"List directory contents.\"")
    #:see-also '("command-spec-doc" "command-spec-without-doc" "config-env-set-command-doc"))

   "command-spec-without-doc"
   (api-doc
    "command-spec-without-doc"
    "(command-spec-without-doc spec)"
    "Return a copy of command-spec SPEC with its custom documentation string removed."
    #:see-also '("command-spec-doc" "command-spec-with-doc" "config-env-remove-command-doc"))

   "bind-shell-command"
   (api-doc
    "bind-shell-command" "(bind-shell-command shell-name target)"
    (list "Bind a shell command name to a target: the sh-def-value returned by define-sh (follows redefinitions), a definition symbol (follows redefinitions), a command-ref, or a command-spec (captured by value)."
          "In the SHELL-NAME position a bare identifier is taken literally and converted to its string name (ls => \"ls\"). String literals and expressions producing strings are also accepted."
          "TARGET is evaluated as an ordinary Racket expression, so a define-sh name needs no quote. Use a quoted symbol or (def-ref 'name) for config-only definitions, and a command-spec for a frozen/captured implementation."
          "Overriding an existing shell binding (including a default builtin/external name) is allowed and reports an override warning on stderr unless #:override? #t or bind-shell-command/override is used.")
    #:examples '("(bind-shell-command greet greet)" "(bind-shell-command say-shell say)" "(bind-shell-command \"greet-by-key\" 'greet)" "(bind-shell-command ls-fixed (make-external-spec \"ls\"))")
    #:see-also '("define-sh" "unbind-shell-command" "env-bind-shell-command"))

   "bind-shell-command/override"
   (api-doc
    "bind-shell-command/override" "(bind-shell-command/override shell-name target)"
    "Explicit-override alias for bind-shell-command: bind SHELL-NAME to TARGET without emitting a duplicate-binding warning."
    #:examples '("(bind-shell-command/override ls my-ls)")
    #:see-also '("bind-shell-command" "define-sh/override"))

   "unbind-shell-command"
   (api-doc
    "unbind-shell-command" "(unbind-shell-command shell-name)"
    (list "Unbind a shell command name with a tombstone so it no longer resolves in the shell."
          "SHELL-NAME is normally a bare identifier (converted to its string name) or a string/expression producing a string.")
    #:examples '("(unbind-shell-command greet)" "(unbind-shell-command \"greet\")")
    #:see-also '("define-sh" "bind-shell-command"))

   "with-explicit-override"
   (api-doc
    "with-explicit-override" "(with-explicit-override body ...)"
    (list "Evaluate BODY ... while suppressing duplicate-name override warnings emitted by env/session operations."
          "This is the explicit override primitive for expressions that combine several operations, so intentional overrides stay quiet without contextual heuristics. Shell code can use `set +o warn-overrides`; individual APIs also accept `#:override? #t`.")
    #:examples
    (list "(with-explicit-override"
          "  (env-use (env-set-var (current-env) \"FOO\" \"new\")))")
    #:see-also '("env-use" "env-add" "env-set-var" "define-sh/override" "bind-shell-command/override"))

   ;; first-class shell computations
   "sh-cmd"
   (api-doc
    "sh-cmd" "(sh-cmd program arg ...)"
    "Build a lazy sh-comp that runs a shell command through the active session context; resolution happens at execution time."
    #:examples '("(sh-run (sh-cmd \"echo\" \"hello\"))")
    #:see-also '("sh-cmd*" "sh-pipe" "sh-parse" "sh-run"))

   "sh-cmd*"
   (api-doc
    "sh-cmd*" "(sh-cmd* program arg ...)"
    "Like sh-cmd, but zero-argument procedures in ARG are called to produce the argument value at construction time."
    #:examples '("(sh-cmd* \"echo\" (lambda () (number->string 42)))")
    #:see-also '("sh-cmd"))

   "sh-seq"
   (api-doc
    "sh-seq" "(sh-seq comp ...)"
    "Run computations in sequence; the resulting status is the last computation's status."
    #:examples '("(sh-run (sh-seq (sh-cmd \"echo\" \"a\") (sh-cmd \"echo\" \"b\")))")
    #:see-also '("sh-and" "sh-or" "sh-pipe" "sh-bind"))

   "sh-and"
   (api-doc
    "sh-and" "(sh-and comp ...)"
    "Run computations left to right while each returns status 0, stopping at the first failure."
    #:examples '("(sh-run (sh-and (sh-cmd \"true\") (sh-cmd \"echo\" \"ok\")))")
    #:see-also '("sh-seq" "sh-or" "sh-not"))

   "sh-or"
   (api-doc
    "sh-or" "(sh-or comp ...)"
    "Run computations left to right until one returns status 0, stopping at the first success."
    #:examples '("(sh-run (sh-or (sh-cmd \"false\") (sh-cmd \"echo\" \"fallback\")))")
    #:see-also '("sh-seq" "sh-and" "sh-not"))

   "sh-not"
   (api-doc
    "sh-not" "(sh-not comp)"
    "Negate a computation's status: 0 becomes 1 and non-zero becomes 0."
    #:examples '("(sh-run (sh-not (sh-cmd \"false\")))")
    #:see-also '("sh-and" "sh-or"))

   "sh-subshell"
   (api-doc
    "sh-subshell" "(sh-subshell comp)"
    "Run a computation in an isolated subshell-like context: config/runtime changes are discarded while status and effects are kept."
    #:examples '("(sh-run (sh-subshell (sh-seq (sh-cmd \"export\" \"TMP=1\") (sh-cmd \"false\"))))")
    #:see-also '("sh-group" "sh-seq"))

   "sh-group"
   (api-doc
    "sh-group" "(sh-group comp)"
    "Group a computation without adding a subshell boundary (identity/normalize helper).")

   "sh-pipe"
   (api-doc
    "sh-pipe" "(sh-pipe comp ...)"
    "Connect computations as a pipeline: each stage's captured stdout feeds the next stage's stdin; status is the last stage's status."
    #:examples
    (list "(sh-run"
          " (sh-pipe (sh-cmd \"echo\" \"hello\")"
          "          (sh-cmd \"tr\" \"a-z\" \"A-Z\")))"
          ";; => HELLO")
    #:see-also '("sh-cmd" "sh-parse" "sh-seq"))

   "sh-bind"
   (api-doc
    "sh-bind" "(sh-bind comp fn)"
    "Run COMP, then call (fn status) to obtain the next computation to run in the updated context."
    #:examples
    (list "(sh-run"
          " (sh-bind (sh-cmd \"true\")"
          "          (λ (status) (if (zero? status)"
          "                          (sh-cmd \"echo\" \"ok\")"
          "                          (sh-cmd \"echo\" \"failed\")))))")
    #:see-also '("sh-run" "sh-seq"))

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

   "racket-command-comp"
   (api-doc
    "racket-command-comp" "(racket-command-comp thunk [description])"
    "Lift a zero-argument Racket thunk into a sh-comp, adapting string/bytes/char to stdout, integer/boolean to status, void to 0, (values status output), or a returned sh-comp/procedure. This is the adapter used by define-sh-lambda."
    #:examples '("(define c (racket-command-comp (lambda () (format \"~a\" (+ 1 2)))))")
    #:see-also '("define-sh-lambda" "make-comp" "normalize-comp"))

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
    #:examples
    (list "(sh-run (sh-cmd \"echo\" \"hi\"))"
          "(sh-run \"export FOO=bar\")")
    #:see-also '("sh-run/string" "sh-run/capture" "sh-cmd" "sh-parse" "define-sh"))

   "sh-run/string"
   (api-doc
    "sh-run/string" "(sh-run/string comp-or-source)"
    "Like sh-run, but capture command stdout into a string and return that string; stderr is routed to the active error port."
    #:examples '("(sh-run/string (sh-cmd \"echo\" \"captured\"))" ";; => \"captured\\n\"")
    #:see-also '("sh-run" "sh-run/capture" "sh-cmd"))

   "sh-run/capture"
   (api-doc
    "sh-run/capture" "(sh-run/capture comp-or-source)"
    "Like sh-run, but capture stdout and stderr separately and return (values status stdout stderr)."
    #:examples '("(sh-run/capture (sh-cmd \"echo\" \"ok\"))" ";; => (values 0 \"ok\\n\" \"\")")
    #:see-also '("sh-run" "sh-run/string" "sh-cmd"))

   "sh-parse"
   (api-doc
    "sh-parse" "(sh-parse source arg ...)"
    (list "Parse shell source into a lazy sh-comp; extra args substitute Racket format placeholders (~a, ...) in order."
          "Use sh-quote for parameter values containing spaces, quotes or shell operators such as ||."
          "Fixed argv commands can use sh-cmd directly; execution resolves variables/commands/config-env at runtime.")
    #:examples
    (list "(sh-run (sh-parse \"ls -a | grep -- ~a\" (sh-quote pattern)))"
          "(define-sh (search (pattern string #:positional? #t))"
          "  (sh-parse \"grep -- ~a /var/log/syslog | head -n ~a\""
          "            (sh-quote pattern) 20))")
    #:notes '("Parsing is pure and never reads config-env/runtime-env; unsupported syntax fails at parse time."
              "Legacy aliases shell-parse/shell-parse-ast remain for older snapshots/configs.")
    #:see-also '("sh-parse-ast" "sh-quote" "sh-cmd" "sh-run" "define-sh"))

   "sh-parse-ast"
   (api-doc
    "sh-parse-ast" "(sh-parse-ast source)"
    "Parse shell source into the surface AST without reading any environment."
    #:examples '("(sh-parse-ast \"echo hi | wc -l\")")
    #:notes '("Useful for inspecting syntax; the result is plain serializable AST data.")
    #:see-also '("sh-parse"))

   "sh-quote"
   (api-doc
    "sh-quote" "(sh-quote string)"
    "Quote a string as a single POSIX shell word for safe substitution into sh-parse source placeholders (~a)."
    #:examples
    (list "(sh-quote \"a||b\")        ;; => \"'a||b'\""
          "(sh-quote \"plain\")       ;; => \"plain\""
          "(sh-parse \"grep -- ~a file\" (sh-quote pattern))")
    #:notes
    (list "Operators such as ||, |, ; and &, globs, variables, spaces and quotes stay literal."
          "Simple words are returned unchanged; empty strings become ''; embedded single quotes use '\\'' escaping.")
    #:see-also '("sh-parse" "sh-cmd"))

   ;; environment snapshot API
   "env"
   (api-doc
    "env" "env? / env-config / env-snapshot"
    "Immutable environment snapshot value holding a pure config-env and its canonical config snapshot."
    #:notes
    (list "Construct env values with current-env, env-empty, env-default, env-add/env-sub, env-set-*, or load-env; env-use installs one into the session."
          "Most env-* operations accept either env or raw config-env and return env values."
          "env snapshots cover config-env only; runtime-env and racket-context are never part of an env snapshot.")
    #:examples
    (list "(define e0 (current-env))"
          "(define e1 (env-set-exported-var e0 \"EDITOR\" \"vim\"))"
          "(env-use e1)")
    #:see-also '("current-env" "env-add" "env-use" "config-env-snapshot" "magicsh-env"))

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
   (api-doc "env-current" "(env-current)" "Return the current session config-env wrapped as an env snapshot."
    #:examples '("(env-current)" "(current-env)")
    #:see-also '("current-env" "env-use" "env-add"))

   "current-env"
   (api-doc "current-env" "(current-env)" "Alias for env-current.")

   "env-use"
   (api-doc
    "env-use" "(env-use env [#:override? bool])"
    "Replace the current session config-env with env (snapshot semantics) and return the installed env; runtime-env and racket-context are untouched. Same-name overrides against the current config are reported to stderr unless #:override? #t is supplied."
    #:examples
    (list "(env-use (env-set-var (current-env) \"FOO\" \"bar\"))"
          "(env-use (env-add (load-env \"~/.config/magic/env\")"
          "                  (current-env)))")
    #:see-also '("current-env" "env-add" "load-env" "save-env" "magicsh-env"))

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
   (api-doc "env-ref-shell" "(env-ref-shell env)" "Return an env slice containing shell vars, exports and shell functions/bindings.")

   "env-add"
   (api-doc
    "env-add" "(env-add env1 env2 ... [#:override? bool])"
    "Right-biased overlay of two or more env snapshots (later env wins); overrides are reported to stderr unless #:override? #t is supplied."
    #:examples
    (list "(env-add (current-env) (load-env \"~/.config/magic/env\"))"
          "(env-use (env-add env1 env2 env3))")
    #:see-also '("env-sub" "env-merge" "env-use" "load-env"))

   "env-merge"
   (api-doc "env-merge" "(env-merge env ...)" "Overlay zero or more env snapshots; 0 -> env-empty, 1 -> that env.")

   "env-overlay"
   (api-doc "env-overlay" "(env-overlay env ...)" "Alias for env-merge.")

   "env-sub"
   (api-doc
    "env-sub" "(env-sub env category key ...)"
    "Remove category entries from env using tombstone/unbind/unset semantics and return a new env."
    #:examples
    (list "(env-sub (current-env) 'var \"FOO\")"
          "(env-sub env 'binding \"ll\")"
          "(env-sub env 'meta)")
    #:notes '("For meta, env-sub with no keys clears all metadata.")
    #:see-also '("env-add" "env-set-var" "env-unbind-shell-command"))

   "env-load"
   (api-doc
    "env-load" "(env-load path)"
    "Load and validate a saved env snapshot from PATH (checks the snapshot digest) and return an env value. When a session is active, entries that would override the current config are reported to stderr unless #:override? #t is supplied (load-env itself still does not apply the env)."
    #:examples
    (list "(define e (load-env \"~/.config/magic/env\"))"
          "(env-use e)")
    #:see-also '("load-env" "env-save" "env-use" "magicsh-startup"))

   "load-env"
   (api-doc "load-env" "(load-env path)" "Alias for env-load.")

   "env-save"
   (api-doc
    "env-save" (list "(env-save env path)" "(env-save path)")
    "Write an env snapshot to PATH; with only PATH, save the current session env."
    #:examples
    (list "(save-env (env-set-exported-var (current-env) \"FOO\" \"1\")"
          "          \"~/.config/magic/env\")"
          "(save-env \"~/.config/magic/env\")")
    #:see-also '("save-env" "env-load" "magicsh-startup"))

   "save-env"
   (api-doc "save-env" "(save-env env path)" "Alias for env-save.")

   "print-save-env"
   (api-doc
    "print-save-env"
    (list "(print-save-env path [port] #:color? ... #:sections ... #:all? ... #:max-width ... #:max-entries ...)"
          "(print-save-env)")
    "Load a saved env snapshot file and print it canonically with env-print formatting (newline-terminated sections/entries, embedded value newlines escaped). With no path (or #f/empty string), prints the current session environment; returns void."
    #:examples
    (list "(print-save-env \"~/.config/magic/env\")"
          "(print-save-env \"~/.config/magic/env\" #:color? #f #:sections '(vars))")
    #:notes
    '("Useful in the REPL because load-env/save-env/env-use return env values; top-level env values are not auto-printed.")
    #:see-also '("env-print" "save-env" "load-env" "magicsh-env"))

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
    "Return a new env with a sh-def command definition added (pure env version of define-sh)."
    #:examples
    (list "(define e1 (env-define-sh (env-empty) '(greet who)"
          "                  '(sh-cmd \"echo\" who)))"
          "(define e2 (env-bind-shell-command e1 \"greet\" 'greet))"
          "(env-use e2)")
    #:see-also '("env-bind-shell-command" "define-sh" "bind-shell-command"))

   "env-set-def"
   (api-doc "env-set-def" "(env-set-def env key spec)" "Return a new env with command definition KEY set to command-spec SPEC.")

   "env-command-doc"
   (api-doc
    "env-command-doc" "(env-command-doc env target)"
    "Return custom documentation for TARGET from env without mutating the session."
    #:examples '("(env-command-doc (current-env) \"greet\")"))

   "env-set-command-doc"
   (api-doc
    "env-set-command-doc" "(env-set-command-doc env target doc)"
    "Return a new env with documentation string DOC attached to the resolved command in ENV."
    (list "Because docs live in command-spec meta inside env, updating docs on an external env value stays local to that env closure; use env-use to install it."
          "TARGET may be a definition symbol or shell binding name string; for capture-ref bindings only the captured spec in that env changes."
          "DOC is a string; newlines are preserved when rendered.")
    #:examples
    (list "(define pack (env-bind-shell-command (env-define-sh (env-empty) '(greet who) '(sh-cmd \"echo\" who)) \"greet\" 'greet))"
          "(define documented (env-set-command-doc pack \"greet\" \"Greet WHO.\"))"
          "(env-command-doc documented \"greet\") ;; => \"Greet WHO.\""
          "(env-command-doc pack \"greet\")      ;; => #f (original env unchanged)")
    #:see-also '("env-remove-command-doc" "set-command-doc!" "env-command-doc" "env-use"))

   "env-remove-command-doc"
   (api-doc
    "env-remove-command-doc" "(env-remove-command-doc env target)"
    "Return a new env with the custom documentation string removed from the resolved command."
    (list "The original env is unchanged; use env-use to install the returned env."
          "TARGET may be a definition symbol or shell binding name string.")
    #:see-also '("env-set-command-doc" "remove-command-doc!" "set-command-doc!"))

   "env-remove-def"
   (api-doc "env-remove-def" "(env-remove-def env key)" "Return a new env with command definition KEY removed.")

   "env-bind-shell-command"
   (api-doc
    "env-bind-shell-command" "(env-bind-shell-command env \"name\" target)"
    "Return a new env binding shell command name to a definition key or captured command-spec."
    #:examples
    (list "(env-bind-shell-command (current-env) \"greet\" 'greet)")
    #:see-also '("env-define-sh" "config-env-bind-shell-command" "env-bind"))

   "env-bind"
   (api-doc "env-bind" "(env-bind env \"name\" target)" "Alias for env-bind-shell-command.")

   "env-unbind-shell-command"
   (api-doc "env-unbind-shell-command" "(env-unbind-shell-command env \"name\")" "Return a new env with shell command name unbound.")

   "env-set-meta"
   (api-doc "env-set-meta" "(env-set-meta env hash)" "Return a new env with metadata replaced by HASH.")

   "env-print"
   (api-doc
    "env-print" "(env-print [target] [port] #:color? ... #:sections ... #:all? ...)"
    "Print an env snapshot or current session with readable, optionally colored sections."
    #:examples
    (list "(env-print)"
          "(env-print (current-env) #:sections '(vars bind) #:color? #f)")
    #:notes
    (list "Sections: vars, exp, repl, shell, bind, meta, runtime, inherited, extra, racket."
          "Options include #:color? ('auto/#t/#f), #:sections, #:all?, #:max-width and #:max-entries."
          "Without target, prints the current session (config-env + runtime-env + racket-context).")
    #:see-also '("env->lines" "print-env" "magicsh-env"))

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

   "config-env-command-doc"
   (api-doc
    "config-env-command-doc" "(config-env-command-doc cfg target)"
    "Return the custom documentation stored on the resolved command spec in CFG, or #f."
    #:notes '("TARGET may be a definition symbol or a shell command name string."))

   "config-env-set-command-doc"
   (api-doc
    "config-env-set-command-doc" "(config-env-set-command-doc cfg target doc)"
    "Return a new config-env with documentation DOC attached to the resolved command."
    (list "A symbol target updates that command definition."
          "A string target follows its shell binding: def-ref updates the definition; capture-ref updates only that captured command-spec."
          "For a string with no shell binding, an active definition with the same symbol name is updated."))

   "config-env-remove-command-doc"
   (api-doc
    "config-env-remove-command-doc" "(config-env-remove-command-doc cfg target)"
    "Return a new config-env with the custom documentation string removed from the resolved command.")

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

   "config-env-snapshot"
   (api-doc "config-env-snapshot" "(config-env-snapshot cfg)" "Return the canonical config-snapshot (version/data/digest) for cfg."
    #:examples '("(config-env-snapshot (env-config (current-env)))")
    #:see-also '("config-env-from-snapshot" "config-env-digest" "env-digest"))

   "config-env-from-snapshot"
   (api-doc "config-env-from-snapshot" "(config-env-from-snapshot snapshot)" "Restore a config-env from a validated config-snapshot value."
    #:examples '("(define restored (config-env-from-snapshot snap))" "(env-use restored)")
    #:see-also '("config-env-snapshot" "env-use"))

   "config-env=?"
   (api-doc "config-env=?" "(config-env=? a b)" "Return #t when two config-env values are equivalent.")

   "config-env-digest"
   (api-doc "config-env-digest" "(config-env-digest cfg)" "Return the canonical SHA-1 digest string for cfg.")

   "config-env-overlay"
   (api-doc "config-env-overlay" "(config-env-overlay base overlay)" "Right-biased pure overlay of two config-env values.")

   "config-env-diff"
   (api-doc "config-env-diff" "(config-env-diff base target)" "Return the pure diff structure between two config-env values.")

   ;; prompt generator API (magicsh/prompt.rkt + repl/prompt-api.rkt)
   "prompt-context?"
   (api-doc "prompt-context?" "(prompt-context? v)" "Return #t when v is the immutable prompt-context snapshot passed to prompt generators.")

   "prompt-rgb"
   (api-doc "prompt-rgb" "(prompt-rgb r g b)" "Construct a custom RGB color (components 0..255) for a prompt segment."
            #:examples '("(prompt-rgb 255 128 0)"))

   "prompt-rgb?"
   (api-doc "prompt-rgb?" "(prompt-rgb? v)" "Return #t when v is a prompt RGB color value.")

   "prompt-rgb-r"
   (api-doc "prompt-rgb-r" "(prompt-rgb-r c)" "Return the red channel (0..255) of a prompt RGB color.")

   "prompt-rgb-g"
   (api-doc "prompt-rgb-g" "(prompt-rgb-g c)" "Return the green channel (0..255) of a prompt RGB color.")

   "prompt-rgb-b"
   (api-doc "prompt-rgb-b" "(prompt-rgb-b c)" "Return the blue channel (0..255) of a prompt RGB color.")

   "prompt-color?"
   (api-doc "prompt-color?" "(prompt-color? v)" "Return #t when v is a valid prompt color (#f, prompt-rgb, color symbol, or 0..255 index).")

   "prompt-segment"
   (api-doc "prompt-segment" "(prompt-segment text #:fg color #:bg color #:attrs attrs)" "Construct one styled prompt segment with optional foreground/background color (custom RGB, ANSI color symbol, 0..255 index, or theme role symbol such as 'accent/'muted/'prompt) and face attributes."
            #:examples '("(prompt-segment \"magicsh\" #:fg (prompt-rgb 255 128 0))" "(prompt-segment \"cwd\" #:fg 'muted)")
            #:see-also '("prompt-rgb" "prompt-color" "prompt-style"))

   "prompt-segment?"
   (api-doc "prompt-segment?" "(prompt-segment? v)" "Return #t when v is a prompt-segment value.")

   "prompt-segment-text"
   (api-doc "prompt-segment-text" "(prompt-segment-text seg)" "Return the text string of a prompt segment.")

   "prompt-segment-fg"
   (api-doc "prompt-segment-fg" "(prompt-segment-fg seg)" "Return the foreground color of a prompt segment.")

   "prompt-segment-bg"
   (api-doc "prompt-segment-bg" "(prompt-segment-bg seg)" "Return the background color of a prompt segment.")

   "prompt-segment-attrs"
   (api-doc "prompt-segment-attrs" "(prompt-segment-attrs seg)" "Return the face attribute symbols of a prompt segment.")

   "prompt-output?"
   (api-doc "prompt-output?" "(prompt-output? v)" "Return #t when v is a valid prompt output (string, prompt-segment, or list of outputs).")

   "prompt-text"
   (api-doc "prompt-text" "(prompt-text s)" "Return a prompt function that always returns plain string S.")

   "prompt-concat"
   (api-doc "prompt-concat" "(prompt-concat part ...)" "Return a prompt function concatenating PART functions or literal values; segmented parts are preserved as a list of segments while all-plain parts return a string."
            #:examples '("(prompt-concat (prompt-segment \"magicsh\" #:fg (prompt-rgb 255 128 0)) (prompt-text \":\") prompt-cwd-short)"))

   "prompt-join"
   (api-doc "prompt-join" "(prompt-join sep part ...)" "Return a prompt function joining evaluated parts with SEP, preserving segmented outputs.")

   "prompt-if"
   (api-doc "prompt-if" "(prompt-if pred then else)" "Return a prompt function choosing THEN or ELSE by evaluating PRED on the prompt-context.")

   "prompt-when"
   (api-doc "prompt-when" "(prompt-when pred then [else])" "Return a prompt function emitting THEN when PRED is true, otherwise ELSE (default empty string).")

   "prompt-map"
   (api-doc "prompt-map" "(prompt-map proc part)" "Return a prompt function applying PROC to the value produced by PART.")

   "prompt-wrap"
   (api-doc "prompt-wrap" "(prompt-wrap pre post part)" "Return a prompt function wrapping PART output with PRE and POST.")

   "prompt-format"
   (api-doc "prompt-format" "(prompt-format fmt part ...)" "Return a prompt function formatting evaluated PART values with Racket format string FMT as a plain string."
            #:examples '("(prompt-format \"~a@~a \" prompt-user prompt-host)"))

   "prompt-color"
   (api-doc "prompt-color" "(prompt-color fg part)" "Return a prompt function applying foreground color FG (RGB, color symbol, or theme role) to all pieces produced by PART, preserving segmentation."
            #:examples '("(prompt-color (prompt-rgb 0 200 255) prompt-cwd-short)")
            #:see-also '("prompt-style" "prompt-segment" "prompt-rgb"))

   "prompt-style"
   (api-doc "prompt-style" "(prompt-style part #:fg color #:bg color #:attrs attrs)" "Return a prompt function applying foreground/background color and attributes to all pieces produced by PART."
            #:examples '("(prompt-style prompt-cwd-short #:fg (prompt-rgb 0 200 255) #:attrs '(bold))")
            #:see-also '("prompt-color" "prompt-segment"))
   "prompt-cwd"
   (api-doc "prompt-cwd" "(prompt-cwd ctx)" "Return the full current working directory string.")

   "prompt-cwd-short"
   (api-doc "prompt-cwd-short" "(prompt-cwd-short ctx)" "Return the current working directory with the HOME prefix shortened to ~.")

   "prompt-cwd-base"
   (api-doc "prompt-cwd-base" "(prompt-cwd-base ctx)" "Return the basename of the current working directory.")

   "prompt-previous-cwd"
   (api-doc "prompt-previous-cwd" "(prompt-previous-cwd ctx)" "Return the previous working directory string (empty when unavailable).")

   "prompt-previous-cwd-short"
   (api-doc "prompt-previous-cwd-short" "(prompt-previous-cwd-short ctx)" "Return the previous working directory with HOME shortened to ~.")

   "prompt-status"
   (api-doc "prompt-status" "(prompt-status ctx)" "Return the last user command exit status integer captured in the context.")

   "prompt-mode"
   (api-doc "prompt-mode" "(prompt-mode ctx)" "Return the input mode symbol ('shell or 'repl).")

   "prompt-shell-name"
   (api-doc "prompt-shell-name" "(prompt-shell-name ctx)" "Return the runtime shell name string.")

   "prompt-user"
   (api-doc "prompt-user" "(prompt-user ctx)" "Return the current user name string from the session environment.")

   "prompt-host"
   (api-doc "prompt-host" "(prompt-host ctx)" "Return the current host name string from the session environment.")

   "prompt-now"
   (api-doc "prompt-now" "(prompt-now ctx [fmt])" "Return the context timestamp as an ISO-like string, or format six date fields with FMT.")

   "prompt-var"
   (api-doc "prompt-var" "(prompt-var ctx name [default])" "Return shell variable NAME from config-env/runtime-env, or DEFAULT."
            #:examples '("(prompt-var ctx \"PROMPT_TAG\" \"\")"))

   "set-prompt!"
   (api-doc "set-prompt!" "(set-prompt! gen)" "Install GEN as both shell and repl prompt generator for the current session."
            #:examples '("(set-prompt! (λ (ctx) (string-append (prompt-cwd-short ctx) \" $ \")))"))

   "set-shell-prompt!"
   (api-doc "set-shell-prompt!" "(set-shell-prompt! gen)" "Install GEN as the shell-mode prompt generator for the current session.")

   "set-repl-prompt!"
   (api-doc "set-repl-prompt!" "(set-repl-prompt! gen)" "Install GEN as the repl-mode prompt generator for the current session.")

   "prompt-run/string"
   (api-doc "prompt-run/string" "(prompt-run/string ctx spec)" "Synchronously run a shell s-expression computation or shell source against the prompt context snapshot, capturing stdout as a string without committing state changes."
            #:examples '("(string-trim (prompt-run/string ctx (sh-cmd \"echo\" \"main\")))")
            #:notes '("Prompt generation runs synchronously before display; cache expensive command output yourself."))

   ;; sh-def-value handle from repl/api + repl/value
   "sh-def-value"
   (api-doc
    "sh-def-value" "(sh-def-value name spec proc)"
    "Callable definition handle returned by define-sh; stores the definition key, command-spec and compiled repl procedure."
    #:examples
    (list "(define greet (define-sh (greet who) (sh-cmd \"echo\" who)))"
          "(sh-def-value? greet)          ;; => #t"
          "(sh-run (greet \"world\"))    ;; => 0")
    #:notes '("Calling it with command arguments returns a lazy sh-comp, so (sh-run (greet \"world\")) works.")
    #:see-also '("define-sh" "sh-def-value?" "bind-shell-command"))

   "sh-def-value?"
   (api-doc "sh-def-value?" "(sh-def-value? v)" "Return #t when v is a sh-def-value returned by define-sh."
    #:examples '("(sh-def-value? (define-sh (hi x) (sh-cmd \"echo\" x)))")
    #:see-also '("define-sh" "sh-def-value"))))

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
                      "Tab               open shell completion (shell mode); indent/accept completion otherwise"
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
    "Startup boot scripts loaded before the TUI starts."
    (list (cons section-description
                (list "~/.config/magic/boot    shell source, executed first via run-source"
                      "~/.config/magic/boot-r  repl source, evaluated second via the full repl evaluator"
                      "~/.config/magic/config  reserved configuration file name (loader placeholder for now)"))
          (cons section-notes
                (list "Startup preflight checks Linux OS, interactive terminal, startup directory, and boot/boot-r syntax before TUI setup."
                      "Shell boot: exports, aliases, cd, shell functions/bindings."
                      "Repl boot-r: define-sh, bind-shell-command, require, Racket defines,"
                      "  prompt generators via set-shell-prompt!/set-repl-prompt!, and env snapshot APIs such as (env-use (load-env PATH))."
                      "The reserved config file is not executed/loaded yet; its feature is a placeholder."
                      "Missing files are skipped; syntax/runtime errors are reported clearly and startup continues."
                      "Both boot scripts only modify the session; process cwd/env remain untouched."))
          (cons section-examples
                (list ";; ~/.config/magic/boot"
                      "export EDITOR=vim"
                      "alias ll='ls -l'"
                      ""
                      ";; ~/.config/magic/boot-r"
                      "(env-use (env-add (load-env \"/home/me/.config/magic/env\")"
                      "                  (current-env)))"
                      "(define greet (define-sh (greet who) (sh-cmd \"echo\" who)))"
                      "(bind-shell-command \"greet\" greet)"
                      "(set-shell-prompt! (prompt-format \"~a $ \" prompt-cwd-short))"))))

   "magicsh-prompt"
   (topic-doc
    "magicsh-prompt"
    "Prompt generators: a prompt is a Racket function (prompt-context -> prompt-output)."
    (list (cons section-description
                (list "Prompt is not an escape/template language: compose Racket functions instead."
                      "A prompt-output is a string, a prompt-segment, or a list of outputs."
                      "Each prompt-segment can carry a custom RGB foreground/background color and face attributes."
                      "A generator receives an immutable prompt-context snapshot (mode, cwd, previous-cwd,"
                      "  status, shell-name, user, host, now, config-env, runtime-env, session)."
                      "State readers: prompt-cwd, prompt-cwd-short, prompt-cwd-base, prompt-status, prompt-var, ..."
                      "Combinators: prompt-text, prompt-concat, prompt-join, prompt-if, prompt-when, prompt-map, prompt-wrap, prompt-format, prompt-color, prompt-style."
                      "Install from ~/.config/magic/boot-r with set-shell-prompt! / set-repl-prompt! / set-prompt!."
                      "Generators live in racket-context runtime state, not in config-env snapshots."
                      "prompt-run/string synchronously captures a shell s-expression result; its state changes are not committed."))
          (cons section-examples
                (list ";; ~/.config/magic/boot-r"
                      "(define my-prompt"
                      "  (prompt-concat"
                      "    (prompt-segment \"magicsh\" #:fg (prompt-rgb 255 200 0) #:attrs '(bold))"
                      "    (prompt-text \":\")"
                      "    (prompt-color (prompt-rgb 120 200 255) prompt-cwd-short)"
                      "    (prompt-when (λ (ctx) (not (zero? (prompt-status ctx))))"
                      "                 (prompt-map (λ (s) (format \" [~a]\" s)) prompt-status))"
                      "    (prompt-text \" $ \")))"
                      "(set-shell-prompt! my-prompt)"
                      "(set-repl-prompt! (prompt-format \"magicsh(repl)> \"))"))))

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
                      "  full alias expansion, signals outside the trap whitelist, brace expansion, select/time."
                      "Use sh-parse / sh-parse-ast to bridge shell syntax into repl code."))))

   "magicsh-env"
   (topic-doc
    "magicsh-env"
    "Configuration and runtime environment model."
    (list (cons section-description
                (list "config-env: pure, snapshot-able shell configuration:"
                      "  command-defs, shell-bindings, vars, exports, metadata, tombstones."
                      "runtime-env: per-session state not in snapshots:"
                      "  cwd, previous-cwd, inherited env, $?, positional args, shell-state, host extra."
                      "racket-context: Racket namespace, requires, local defines, session compile cache."))
          (cons section-notes
                (list "Only configuration operations produce a new config-env."
                      "cd changes runtime-env only; export/unset/read/readonly change config-env."
                      "set/alias/trap/umask/hash change runtime-env shell-state only."
                      "define-sh writes command-defs; bind-shell-command writes shell-bindings."
                      "set-command-doc! attaches user docs to command-spec meta; env-set-command-doc does the same purely on an env value."
                      "Tombstones express explicit deletion/unbind/unset across overlays and snapshots."
                      "env snapshots contain config-env only; runtime-env and racket-context are never snapshotted."
                      "Use env-* helpers from repl expressions to inspect, compose, load or save envs."
                      "Duplicate-name overrides are allowed but warned on stderr for command defs, shell bindings, vars/exports/meta, shell functions, aliases, loop/read/getopts/expansion assignments, env-add/env-use, and load-env."
                      "Explicit silent override: #:override? #t, define-sh/override, bind-shell-command/override, with-explicit-override, or shell `set +o warn-overrides`."))
          (cons section-examples
                (list "(define e1 (env-set-exported-var (current-env) \"FOO\" \"bar\"))"
                      "(env-use e1)"
                      "(define e2 (env-add (current-env) (load-env \"~/.config/magic/env\")))"
                      "(env-print e2 #:sections '(vars bind))"))))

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
                      "  with setup/xref + blueboxes + local HTML fallback in the docs helper."))
          (cons section-examples
                (list ";; define + bind + invoke"
                      "(define greet (define-sh (greet who) (sh-cmd \"echo\" who)))"
                      "(bind-shell-command \"greet\" greet)"
                      "(sh-run (sh-parse \"echo ~a\" (sh-quote \"a||b\")))"))))))

(define (project-topic-doc-lines name)
  (hash-ref topic-docs name #f))

(define (project-topic-names)
  (sort (hash-keys topic-docs) string<?))

;; ── exported metadata ─────────────────────────────────────────────────

(define (builtin-doc-ids)
  (sort (map (λ (k) (if (symbol? k) (symbol->string k) k))
             (hash-keys builtin-docs))
        string<?))
