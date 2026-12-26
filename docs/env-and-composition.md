# Environment and Command Composition

The distinguishing feature of magicsh is not just that it implements a shell syntax subset. It turns environments, command definitions, execution, and display configuration into composable, inspectable data.

> Related pages: [User Tutorial](tutorial.md) · [README](../README.md) · [Shell Syntax Support](shell-syntax.md) · [Architecture](../ARCHITECTURE.md)

---

## 1. Core Model: Environments Are Layered, Not One Global Table

| Object | Contents | In config snapshot? | Role |
|---|---|---|---|
| `config-env` | `command-defs`, `shell-bindings`, `vars`, `exports`, `metadata` (including tombstones) | **Yes** | Pure configuration; every config operation returns a new value |
| `env` | `config-env` + canonical `config-snapshot`/digest | **Yes** | Value manipulated by `current-env`, `env-add`, `load-env`, etc. |
| `runtime-env` | `cwd`, `previous-cwd`, `$?`, positional args, `shell-state`, fd table, job runtime | No | Runtime state changed by `cd`, `set`, `alias`, job control, etc. |
| `racket-context` | Racket namespace, required modules, local definition summaries, compile cache | No | Persistent Racket evaluation environment |
| `effective-process-env` | inherited env + runtime `PWD/OLDPWD` + exported config vars + tombstone deletions | No (derived) | Computed only when spawning/executing children |
| `display-profile` | theme, prompt, keymap, input modes, UI command overrides | No | UI display configuration, stored in `ui-context`, not env |

Core consequences:

- **Configuration operations produce a new `config-env`.** Observation commands (`echo`, `pwd`, external commands) leave it unchanged.
- **Runtime is independent.** `cd` changes only `runtime-env`; it does not change `config-env` or the host Racket `current-directory`.
- **Snapshots contain config only.** Restoring a snapshot never changes cwd, host process env, Racket namespace, or jobs.
- **No executable closures in `config-env`.** `define-sh` stores serializable source; compiled handlers live in the `racket-context` session cache.
- **Tombstones represent explicit deletion.** Overlay and snapshot operations preserve "unset/unbind/remove" semantics without mutating older values.

---

## 2. What Operations Affect Which Layer

| Operation | `config-env` | `runtime-env` | `racket-context` |
|---|---|---|---|
| `echo` / `pwd` / `test` / external commands | unchanged | updates `$?` / effects | unchanged |
| `cd` | unchanged | updates `cwd` / `previous-cwd` | unchanged |
| `export` / `unset` / standalone assignment | updates vars / exports | unchanged | unchanged |
| Prefix assignment `FOO=bar cmd` | temporary overlay, not persisted | unchanged | unchanged |
| `read` / `readonly` | updates vars / readonly metadata | unchanged | unchanged |
| `set` / `shift` | read-only with no args | updates options / args | unchanged |
| `alias` / `unalias` / `trap` / `umask` / `hash` | unchanged | updates `shell-state` | unchanged |
| `jobs` / `fg` / `bg` / `wait` / `kill` / `&` | unchanged | updates job runtime | unchanged |
| `exec >file` / `exec 3>file` | unchanged | persists fd table | unchanged |
| `source` / `.` / `eval` / shell functions | depends on inner commands | depends on inner commands | unchanged |
| Multi-stage pipeline / `( )` / `sh-subshell` | isolated | isolated; only status/effects return | unchanged |
| `define-sh` / `define-sh-lambda` | updates `command-defs`, binds REPL name | unchanged | updates compile cache |
| `bind-shell-command` / `unbind-shell-command` | updates `shell-bindings` | unchanged | unchanged |
| `env-*` / `config-env-*` pure functions | return new env; do not touch session | unchanged | unchanged |
| `(env-use ...)` | replaces session `config-env` as a whole | unchanged | unchanged |
| `load-env` / `save-env` | reads/writes a file; does not change session | unchanged | unchanged |
| Racket `define` / top-level `require` | unchanged | unchanged | updates namespace / requires |
| `sh-parse` / `sh-parse-ast` / `sh-quote` | pure construction/parsing; reads no env | unchanged | unchanged |
| `sh-run` / `sh-run/string` | depends on inner commands; threads session | depends on inner commands | depends on inner commands |
| `boot` / `boot-r` | depends on script; session-only | same | `boot-r` may update it |

---

## 3. Environment Snapshots and Pure Algebra

In REPL mode, `config-env` is wrapped in an immutable `env` snapshot object. All environment operations are pure: they return a new `env`, never mutate the input, and never automatically apply to the current session.

### 3.1 Read, construct, compare

```racket
(current-env)                  ; current session config-env snapshot
(env-current)                  ; alias for current-env
(env-empty)                    ; empty configuration
(env-default)                  ; default builtins + bindings
(env? v)
(env=? a b)
(env-digest e)                 ; canonical SHA-1 digest
```

### 3.2 Overlay, slice, subtract

```racket
(env-add e1 e2 e3)             ; right-biased overlay; overrides warn on stderr
(env-merge e1 e2)              ; 0 -> empty, 1 -> identity, >=2 -> env-add
(env-overlay e1 e2)            ; alias for env-merge

(env-sub env 'var "FOO")       ; remove variable via tombstone
(env-sub env 'binding "ll")    ; unbind shell name
(env-sub env 'meta)            ; clear metadata

(env-ref env 'vars)            ; query category: defs/bindings/vars/exports/meta
(env-ref env 'vars "FOO")      ; query one entry

(env-ref-vars env)             ; keep only vars + exports (and var metadata)
(env-ref-repl-func env)        ; keep only active sh-def definitions
(env-ref-shell-func env)       ; shell bindings + non-sh-def definitions
(env-ref-shell env)            ; shell-related slice
```

Slices are projections of active entries; for `sh-def` definitions they do not
preserve removal tombstones. Use `env-sub` to express removals and overlay the
result onto the target env instead of using a slice for subtraction.

### 3.3 Single-entry modifications

```racket
(env-set-var env "FOO" "bar")
(env-unset-var env "FOO")
(env-set-exported env "FOO" #t)
(env-set-exported-var env "FOO" "bar")
(env-unexport env "FOO")
(env-define-sh env '(greet who) '(sh-cmd "echo" who))
(env-remove-def env 'greet)
(env-bind-shell-command env "greet" 'greet)
(env-unbind-shell-command env "greet")
(env-set-meta env (hash 'source "my-config"))
```

Runtime shell options (`set -o pipefail`, `errexit`, `xtrace`, ...) live in
`runtime-env.shell-state` and are intentionally not snapshotted or changed by
`env-use`; `config-env` only stores vars/exports, command definitions/bindings
and metadata.

### 3.4 Save, load, apply

```racket
(env-save env "/home/me/.config/magic/env")   ; save a specific env
(save-env "/home/me/.config/magic/env")       ; save current session env
(load-env "/home/me/.config/magic/env")       ; validate digest and return env
(env-load path)                               ; alias for load-env

(env-use env)                                 ; replace current session config-env
```

Common pattern:

```racket
;; Auto-load and merge a saved env while preserving settings from the boot phase.
;; Right-biased: current-env wins on conflicts.
(env-use (env-add (load-env "/home/me/.config/magic/env")
                  (current-env)))

;; Or derive a modified env and apply it explicitly
(define e1 (env-set-exported-var (current-env) "EDITOR" "vim"))
(env-use e1)
```

Important semantics:

- `env-use` **replaces** `config-env` as a whole. It does not change `runtime-env` (cwd/`$?`/jobs), `racket-context`, or host process env/cwd.
- `load-env` / `save-env` do not switch the session; combine with `env-use` explicitly.
- `env-add` is right-biased and tombstones participate in overlay.
- `env-add`, `env-use`, and `load-env` report same-name overrides to stderr so configuration conflicts are visible.
- The same-name environments are `command-defs` (REPL definitions/shell functions), `shell-bindings`, `vars`, `exports`, and `meta` in `config-env`, plus runtime shell aliases. Overriding an existing name is always allowed, but session-level `define-sh`, `bind-shell-command`, shell function/alias/export operations, loop/read/getopts/expansion assignments, single-entry `env-set-*` helpers, and env composition/loading emit warnings.
- Explicit silent override primitives: `#:override? #t` on env/session APIs, `define-sh/override`, `define-sh-lambda/override`, `bind-shell-command/override`, `(with-explicit-override body ...)`, and shell `set +o warn-overrides`. There is no context-dependent suppression: loops warn by default too.

### 3.5 Inspect environments

Top-level REPL output intentionally does not print large opaque env values. Use:

```racket
(env-print)                                      ; print current session views
(env-print (current-env) #:sections '(vars bind) #:color? #f)
(print-save-env "/home/me/.config/magic/env")    ; load file and print
```

`env-print` sections include: `vars`, `exp`, `repl`, `shell`, `bind`, `meta`, `runtime`, `inherited`, `extra`, `racket`.

---

## 4. Definitions and Shell Bindings Are Separate

### 4.1 `command-spec`: commands are serializable data

`config-env.command-defs` stores `command-spec` values of kinds:

- `builtin`: builtin command id;
- `external`: external program name;
- `sh-def`: s-expression command definition source `(name params body)`;
- `shell-function`: shell-syntax function AST;
- `alias`: alias target;
- `composition`: composition computation description.

`shell-bindings` maps shell command names to `command-ref`s:

- **`def-ref`** (default): points to a definition key; follows redefinitions.
- **`capture-ref`**: captures the current `command-spec`; remains stable even if the definition changes.

Defining a command and exposing a shell name are separate operations, so each can be diffed, snapshotted, unbound, or captured independently.

### 4.2 `define-sh`

```racket
(define greet
  (define-sh (greet who)
    (sh-cmd "echo" (format "hello ~a" who))))

(bind-shell-command greet greet)
```

- `define-sh` writes `config-env.command-defs` and binds the REPL name `greet` to a callable `sh-def-value` handle.
- Redefining an existing command definition is allowed and warns on stderr.
- It does **not** automatically create a shell binding; call `bind-shell-command` explicitly.
- The command name must be a Racket symbol, not a string.
- The body must be a lazy `sh-comp`; nothing executes until the command is invoked. Literal body values such as strings or numbers are rejected at definition time with a hint to use `sh-cmd`, `sh-parse`, or `define-sh-lambda`.
- Three forms are accepted:

```racket
(define-sh (name param ...) body ...)
(define-sh name body ...)
(define-sh name (lambda (params ...) body ...))
```

### 4.3 Typed argument binding

Parameters can be plain symbols (required positional strings) or typed declarations:

```racket
(define-sh (search (pattern string #:positional? #t)
                   (level integer #:aliases '("--level") #:default 2)
                   (color boolean #:aliases '("--color") #:default #f))
  (sh-parse "grep -- ~a -n ~a" (sh-quote pattern) level))
(bind-shell-command search search)
```

Supported types:

- `string`, `integer`, `number`, `boolean`, `flag`, `path`;
- `(enum sym ...)`;
- `(list T)`, `(maybe T)`.

Supported keywords:

- `#:aliases '("-v" "--verbose")`
- `#:short "-a"` / `#:long "--alpha"` / `#:option "--alpha"`
- `#:required? #t` / `#:default value`
- `#:positional? #t`
- `#:repeat? #t`

Argument parsing rules:

- Typed parameters are option-style by default.  Aliases are literal argv
  tokens: alias `-a` matches only `-a`, alias `a` matches only `a`, and alias
  `--alpha` matches only `--alpha` (or inline `--alpha=value`).  No leading
  dash normalization or automatic dash prefixing is performed.
- `#:short`, `#:long`, and `#:option` are just alias containers; what you write
  is exactly what matches.
- `--` ends option parsing; remaining tokens are positional.
- If no alias is declared, the parameter name is used literally as the alias
  (for example parameter `limit` matches `limit`, not `--limit`).
- Parsing and binding are pure; they do not depend on global state.

### 4.4 `define-sh-lambda`: ordinary Racket functions become commands

```racket
(define-sh-lambda (up (who string #:positional? #t))
  (string-upcase who))
(bind-shell-command up up)

(define-sh-lambda (check (n integer #:positional? #t))
  (if (> n 0) 0 3))
(bind-shell-command check check)
```

Return values are lifted automatically:

| Return value | Behavior |
|---|---|
| `string` / `bytes` / `char` | written to stdout, status 0 |
| exact integer | exit status |
| `#t` / `#f` | status 0 / 1 |
| `void` | status 0, no output |
| `(values status output)` | write output and return status |
| `sh-comp` or `sh-ctx -> (values sh-ctx status)` procedure | executed as computation |

Write output via return values, not ambient `display`/`printf` ports. If you need context access or side effects, return a `sh-comp`.

### 4.5 Binding and unbinding

```racket
(bind-shell-command greet greet)
(unbind-shell-command greet)
```

- In the first position a bare identifier is the shell command name (`greet` => `"greet"`); strings and expressions producing strings are still accepted.
- In the second position the target is an ordinary Racket expression: a `define-sh` name works without quoting, while `'name` or `(def-ref 'name)` refers directly to a config-env definition key.
- Overriding an existing shell binding name (including a default builtin/external name) is allowed and warns on stderr.
- Bindings use `def-ref` by default, so redefining `greet` updates shell behavior.
- To freeze an old version, capture its spec explicitly:

```racket
(define old-spec (config-env-def cfg 'greet))
(config-env-bind-shell-command cfg "greet-v1" (capture-ref old-spec))
```

- A binding pointing to a removed definition fails clearly with status 127; it never silently falls through to an external program.
- Unbinding inserts a tombstone that wins in overlays over default bindings.

### 4.6 User documentation travels with command definitions

Every `command-spec` carries a serializable `meta` hash.  User-authored docs
live in `meta['doc]`, so they are part of the configuration data rather than a
global documentation registry:

```racket
(define greet
  (define-sh (greet (who string #:positional? #t))
    (sh-cmd "echo" (format "hello ~a" who))))
(bind-shell-command greet greet)

;; Session convenience: attach a simple doc string to the current config-env.
(set-command-doc! "greet" "Print a greeting for WHO.\nUsage: greet WHO")

;; Remove custom docs and fall back to generated definition docs.
(remove-command-doc! "greet")
```

The pure env operations make the same edit on any env value without touching
the current session:

```racket
(define documented (env-set-command-doc (current-env) "greet"
                                        "Print a greeting for WHO."))
(env-command-doc documented "greet")   ; => "Print a greeting for WHO."
(define cleared (env-remove-command-doc documented "greet"))
(env-command-doc cleared "greet")      ; => #f
(env-command-doc (current-env) "greet") ; => #f (session unchanged)
```

Consequences of storing docs in `command-spec.meta`:

- the doc is just a string stored in `meta['doc]`; newlines are preserved as
  doc lines;
- `save-env` / `load-env` / `env-use` switch docs together with their commands;
- `env-add` overlays a definition and its docs as one right-biased unit;
- `env-set-command-doc` on an external env value updates only that env closure;
- a `def-ref` binding follows doc changes on its definition, while a
  `capture-ref` binding updates only its captured command-spec;
- redefining a `sh-def` preserves its existing custom doc unless explicitly
  cleared or changed.

The docs window (`C-x d`) resolves custom docs from the active session
`config-env`; shell names, REPL definition names, aliases, functions,
compositions, and even external commands with custom docs work locally, while
external commands without custom docs still use async `man(1)` lookup.

---

## 5. Shell S-Expression Composition

S-expression mode is not an appendage to shell strings; it is a first-class composition layer over the same execution engine.

### 5.1 Lazy computations and combinators

```racket
(sh-cmd "echo" "hello")                 ; program + args
(sh-cmd* "echo" (λ () "computed"))      ; argument thunks evaluated at construction
(sh-seq comp1 comp2)                    ; sequential; status of last computation
(sh-and comp1 comp2)                    ; stop on first failure
(sh-or comp1 comp2)                     ; stop on first success
(sh-not comp)                           ; invert status
(sh-group comp)                         ; group without isolation
(sh-subshell comp)                      ; isolate config/runtime changes
(sh-pipe comp1 comp2 ...)               ; pipeline: stdout -> stdin
(sh-bind comp (λ (status) next-comp))   ; dynamically choose next computation by status
(make-comp (λ (ctx) ...))               ; direct sh-ctx -> ctx/status computation
(racket-command-comp thunk)             ; lift a Racket thunk into a command computation
```

Example:

```racket
(define comp
  (sh-seq
   (sh-cmd "echo" "a")
   (sh-and (sh-cmd "true") (sh-cmd "echo" "b"))
   (sh-or  (sh-cmd "false") (sh-cmd "echo" "c"))))

(comp-display comp)       ; human-readable description
(sh-run comp)             ; execute and update session

(sh-run
 (sh-bind (sh-cmd "true")
          (λ (status)
            (if (zero? status)
                (sh-cmd "echo" "ok")
                (sh-cmd "echo" "failed")))))
```

### 5.2 `sh-parse` / `sh-parse-ast` / `sh-quote`

`sh-parse` bridges shell source text into a lazy `sh-comp`:

```racket
(define c (sh-parse "ls -a | grep -- ~a" (sh-quote pattern)))
(sh-run c)
```

- Extra arguments substitute Racket `format` placeholders (`~a`, ...) in order.
- Parsing is pure and reads no config-env, runtime-env, aliases, or cwd.
- Expansion and command resolution happen at execution time.
- Use `sh-quote` for untrusted values; it quotes one POSIX shell word safely.
- `sh-parse-ast` returns serializable AST data for inspection/tooling without execution.
- Unsupported syntax fails at parse time; it is not silently reinterpreted.

Composing shell syntax inside `define-sh`:

```racket
(define-sh (find-line (pat string #:positional? #t))
  (sh-parse
   "printf 'alpha\\nbeta\\n' | grep -F -- ~a"
   (sh-quote pat)))

(bind-shell-command search find-line)
```

### 5.3 `sh-run` / `sh-run/string`

```racket
(sh-run (sh-cmd "echo" "hi"))                 ; returns status; threads session state
(sh-run "export FOO=bar")                     ; also accepts shell source strings
(sh-run/string (sh-cmd "echo" "captured"))    ; => "captured\n"
(sh-run/capture (sh-cmd "echo" "ok"))         ; => (values 0 "ok\n" "")
```

- All run through the active session hook and the normal `run-source` / `run-command` boundary.
- They synchronize config-env/runtime-env and return status or captured output.
- `sh-run/string` captures stdout; stderr is routed to the active error port (normal IO rules).
- `sh-run/capture` returns `(values status stdout stderr)` for scripts that need all three.

### 5.4 Higher-order composition: retry any computation

Because `sh-comp` is a value, ordinary Racket higher-order functions compose
new control flow. This `retry` combinator uses `sh-bind` recursively to run a
computation up to `n` times:

```racket
(define (retry n comp)
  (sh-bind comp
           (λ (status)
             (cond
               [(zero? status) (sh-cmd "true")]
               [(<= n 1)       (sh-cmd "false")]
               [else           (retry (sub1 n) comp)]))))

(define-sh (wait-for-cache)
  (retry 3 (sh-cmd "test" "-f" "/tmp/cache.json")))
(bind-shell-command wait-for-cache wait-for-cache)
```

### 5.5 A real composition: branching, piping, and shell-syntax bridge

This command combines typed parameters, `sh-bind` status branching, `sh-pipe`
stages, and `sh-parse`/`sh-quote` for a shell-syntax error path:

```racket
(define-sh (scan (phrase string #:positional? #t)
                 (dir path #:positional? #t #:default ".")
                 (max integer #:aliases '("--max") #:default 10))
  (sh-seq
   (sh-cmd "echo" (format "scanning ~a under ~a" phrase dir))
   (sh-bind
    (sh-cmd "test" "-d" dir)
    (λ (status)
      (if (zero? status)
          (sh-pipe
           (sh-cmd "grep" "-R" "-n" "--" phrase dir)
           (sh-cmd "head" "-n" (number->string max)))
          (sh-parse "echo ~a >&2; false"
                    (sh-quote (format "not a directory: ~a" dir))))))))
(bind-shell-command scan scan)
```

---

## 6. Prompt Is a Function over the Session Environment

A prompt is not a bash/zsh template string. It is a function:

```racket
prompt-context -> prompt-output
```

`prompt-context` is an immutable snapshot taken immediately before display:

- `mode` (`'shell` or `'repl`)
- `cwd`, `previous-cwd`
- `status` (last user command status; preserved while the prompt is generated)
- `shell-name`, `user`, `host`, `now`
- `config-env`, `runtime-env`, `session`
- `run-string`: controlled shell s-expression capture runner

### 6.1 Output shapes

`prompt-output` can be:

- a plain string (may contain ANSI SGR);
- a `prompt-segment`: text plus optional `#:fg` / `#:bg` / `#:attrs`;
- a list of strings/segments (nested lists allowed).

Colors can be:

- custom RGB: `(prompt-rgb 255 128 0)`;
- theme role symbols: `'accent`, `'muted`, `'prompt`, etc. (resolved through the active theme);
- ANSI color names or 0..255 color indices.

Unstyled positions inherit the active prompt role face; explicitly styled segments keep their own face.

### 6.2 State readers and combinators

State readers:

```racket
prompt-cwd
prompt-cwd-short       ; HOME -> ~
prompt-cwd-base
prompt-previous-cwd
prompt-previous-cwd-short
prompt-status          ; integer exit status
prompt-mode            ; 'shell / 'repl
prompt-shell-name
prompt-user
prompt-host
prompt-now
prompt-var             ; read shell variable from config-env/runtime-env
```

Combinators:

```racket
prompt-text
prompt-concat
prompt-join
prompt-if
prompt-when
prompt-map
prompt-wrap
prompt-format
prompt-color           ; foreground color for a part
prompt-style           ; #:fg / #:bg / #:attrs
```

Segmented color examples:

```racket
(prompt-segment "magicsh" #:fg (prompt-rgb 255 200 0) #:attrs '(bold))
(prompt-color (prompt-rgb 0 200 255) prompt-cwd-short)
(prompt-style prompt-cwd-short #:fg (prompt-rgb 0 200 255) #:attrs '(bold))
```

### 6.3 Install a prompt

In `~/.config/magic/boot-r`:

```racket
(define my-prompt
  (prompt-concat
   (prompt-segment "magicsh" #:fg (prompt-rgb 255 200 0) #:attrs '(bold))
   (prompt-text ":")
   (prompt-color (prompt-rgb 120 200 255) prompt-cwd-short)
   (prompt-when (λ (ctx) (not (zero? (prompt-status ctx))))
                (prompt-map (λ (s) (format " [~a]" s)) prompt-status))
   (prompt-text " $ ")))

(set-shell-prompt! my-prompt)
(set-repl-prompt!
 (prompt-concat
  (prompt-segment "magicsh" #:fg 'accent)
  (prompt-segment "(repl)" #:fg 'accent)
  (prompt-segment "> " #:fg 'prompt)))
```

- `set-prompt!` sets both shell and REPL prompts.
- `set-shell-prompt!` and `set-repl-prompt!` set one mode each.
- Generators are closures stored in the `racket-context` runtime cache, never in `config-env` snapshots.
- A generator exception or invalid return type falls back to the built-in prompt without breaking input.
- Prompts are evaluated immediately before display so `$?`, cwd, and mode are fresh.

### 6.4 Using shell s-expressions in a prompt

```racket
(require racket/string)

(define (git-branch-prompt ctx)
  (define branch
    (string-trim
     (prompt-run/string ctx
       (sh-cmd "git" "branch" "--show-current"))))
  (if (string=? branch "")
      ""
      (format " (%a)" branch)))

(set-shell-prompt!
 (prompt-concat prompt-cwd-short git-branch-prompt (prompt-text " $ ")))
```

`prompt-run/string` synchronously executes a shell s-expression or shell source against the prompt context snapshot and captures stdout. It **does not commit** config/runtime changes made by that execution. Because it runs synchronously before display, expensive queries should be cached by the user.

---

## 7. Startup Scripts and `~/.config/magic`

magicsh uses a fixed magic configuration directory:

```text
~/.config/magic/
  boot      shell source, loaded first; export / alias / shell functions / cd
  boot-r    REPL source, loaded second; full Racket evaluator for env / define-sh / prompt
  config    reserved for future centralized config (not loaded yet)
```

Load order: `boot` → `boot-r`. `boot-r` can inspect or override results from `boot`.

- Paths come from `default-config-dir` / `boot-path` / `boot-r-path` / `config-path`.
- Missing files are skipped silently; read/parse/eval errors go to stderr and startup continues.
- Scripts modify only the current session, never the host Racket process cwd/env.
- Both scripts execute through the normal session execution boundary, so effects are preserved in the session.

Complete `boot-r` example:

```racket
;; ~/.config/magic/boot-r

;; 1. Merge and apply a saved env (current env wins on conflicts)
(env-use (env-add (load-env "/home/me/.config/magic/env")
                  (current-env)))

;; 2. Define a typed command and bind its shell name
(define greet
  (define-sh (greet (who string #:positional? #t))
    (sh-cmd "echo" (format "hello ~a" who))))
(bind-shell-command greet greet)

;; 3. Define a plain Racket command body
(define-sh-lambda (up (who string #:positional? #t))
  (string-upcase who))
(bind-shell-command up up)

;; 4. Install a custom colored prompt
(set-shell-prompt!
 (prompt-concat
  (prompt-segment "magicsh" #:fg 'accent #:attrs '(bold))
  (prompt-text ":")
  (prompt-color (prompt-rgb 120 200 255) prompt-cwd-short)
  (prompt-text " $ ")))
```

---

## 8. End-to-End Env + Command Workflow

```racket
;; 1. Derive a new config from the current env
(define e1
  (env-set-exported-var (current-env) "PROJECT" "magicsh"))

;; 2. Add an s-expression command definition
(define e2
  (env-define-sh e1
    '(repeat (n integer #:positional? #t) text)
    '(sh-cmd "echo" text)))

;; 3. Bind a shell name
(define e3
  (env-bind-shell-command e2 "repeat" 'repeat))

;; 4. Apply it
(env-use e3)

;; 5. Inspect selected sections
(env-print (current-env) #:sections '(vars repl bind) #:color? #f)

;; 6. Save the snapshot
(save-env (current-env) "/home/me/.config/magic/env")

;; 7. Load, slice, merge, or remove later
(define saved (load-env "/home/me/.config/magic/env"))
(define trimmed (env-sub saved 'binding "repeat"))
```

You can also build a complete env purely without touching the current session, then apply it once. Start from `env-default` when the result should keep builtin commands:

```racket
(define fresh
  (env-add
   (env-default)
   (env-set-exported-var (env-empty) "FOO" "bar")
   (env-define-sh (env-empty) '(hi who) '(sh-cmd "echo" who))))

(env-use fresh)
```

---

## 9. Composition Showcase: Command Packs as Envs

An `env` is not just a variable table: it bundles vars, exports,
command definitions (`sh-def` / shell functions / aliases / compositions), and
shell bindings. That means an entire command library can be built as a pure
value, saved to a file, combined with other libraries, sliced, or reduced with
tombstones.

```racket
;; Build a reusable "ops" command pack purely from env-empty
(define ops-pack
  (let* ([e0 (env-empty)]
         [e1 (env-set-exported-var e0 "DEPLOY_ROOT" "/srv/app")]
         [e2 (env-define-sh
              e1
              '(deploy-check (service string #:positional? #t))
              '(sh-seq
                (sh-cmd "echo" (format "checking ~a" service))
                (sh-parse "printf 'alpha\\nbeta\\n' | grep -F -- ~a"
                          (sh-quote service))))]
         [e3 (env-bind-shell-command e2 "deploy-check" 'deploy-check)]
         [e4 (env-define-sh
              e3
              '(release (version string #:positional? #t))
              '(sh-seq
                (sh-cmd "deploy-check" "api")
                (sh-cmd "echo" (format "releasing ~a" version))))]
         [e5 (env-bind-shell-command e4 "release" 'release)])
    e5))

;; Treat profiles as values; env-add is right-biased
(define base-env
  (env-add (env-empty)
           (env-set-exported-var (env-empty) "PROJECT" "magicsh")
           ops-pack))

(define debug-env
  (env-add base-env
           (env-set-exported-var (env-empty) "DEBUG" "1")
           (env-set-meta (env-empty) (hash 'debug-mode #t))))

;; Save and load profiles without touching the current session
(save-env base-env  "/home/me/.config/magic/base.env")
(save-env debug-env "/home/me/.config/magic/debug.env")

;; Envs compose as values: load + overlay + apply
(define merged
  (env-add (load-env "/home/me/.config/magic/base.env")
           (load-env "/home/me/.config/magic/debug.env")
           (current-env)))          ; rightmost wins on conflicts
(env-use merged)

;; Subtract entries with tombstone semantics
(define minimal
  (env-sub (load-env "/home/me/.config/magic/base.env")
           'binding "release"))
(env-use minimal)

;; Slice an env into focused pieces
(define vars-only (env-ref-vars (load-env "/home/me/.config/magic/base.env")))
(define defs-only (env-ref-repl-func (load-env "/home/me/.config/magic/base.env")))
(define shell-only (env-ref-shell (load-env "/home/me/.config/magic/base.env")))
```

A startup profile can select and combine packs in `boot-r`:

```racket
;; ~/.config/magic/boot-r
(env-use
 (env-add
  (load-env "/home/me/.config/magic/base.env")
  (load-env "/home/me/.config/magic/work.env")
  (current-env)))
```

Why this is powerful:

- **Command libraries are portable values**: definitions + bindings + vars +
  definitions, bindings and metadata travel together in one file.
- **Profiles are algebra**: `env-add` overlays packs, `env-sub` removes entries
  with tombstones, and `env-ref-*` extracts focused slices.
- **Nothing is hidden**: `env-digest` and `env=?` compare snapshots; `env-print`
  inspects sections; `env-use` is the single explicit point where config is
  applied to the session.
- **No accidental side effects**: building, saving, loading, or combining envs
  never changes cwd, jobs, Racket namespace, or the host process environment.

---

## 10. Design Boundaries in One Summary

- **Configuration and runtime are strictly separated**: `config-env` snapshots are serializable, diffable, and overlayable; cwd/`$?`/jobs/Racket namespace never enter them.
- **Definition and binding are separate**: REPL definitions and shell names are two layers; bindings can follow redefinitions or capture a frozen version.
- **Closures never enter configuration**: `define-sh`, shell functions, and compositions store AST/source; compiled handlers are cached per session.
- **Environment operations are pure**: `env-*` return new values; only `env-use` changes the current session.
- **Shell syntax and s-expressions share one executor**: `sh-parse` is only a bridge, not a second interpreter.
- **Prompt is a runtime function**: it can produce segmented/styled output with custom RGB or theme colors, but its closure is not stored in env snapshots.
- **Startup configuration uses the magic directory**: `boot` and `boot-r` load in order, and failures never block startup.

For the process, signal, and UI constraints behind these boundaries, see [ARCHITECTURE.md](../ARCHITECTURE.md).
