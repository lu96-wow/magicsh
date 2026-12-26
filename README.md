# magicsh

**magicsh** is an interactive shell, programmable Racket REPL, and functional TUI in one Linux terminal session.

It is not a wrapper around bash. It puts POSIX-style shell syntax, a snapshot-able configuration environment, first-class command composition, a persistent Racket evaluator, and a pure functional terminal UI into one explicit execution model:

- day-to-day input runs through a POSIX shell subset;
- complex commands can be defined, composed, inspected, and persisted as s-expressions in the same session;
- `config-env`, `runtime-env`, and `racket-context` are separate layers;
- the UI core is an immutable state machine with a pure renderer; terminal effects are injected as capabilities;
- processes, pipes, jobs, and signals use Linux `posix_spawn` / `signalfd` directly instead of Racket `subprocess` or signal handlers.

> Start here:
> - [User Tutorial: Build Your Own Command World](docs/tutorial.md)
>
> Reference pages:
> - [Shell Syntax Support](docs/shell-syntax.md)
> - [Environment and Command Composition](docs/env-and-composition.md)
> - [Architecture](ARCHITECTURE.md)

---

## Highlights

### 1. One session, two first-class input modes

The same input area supports two modes over one shared `session`:

- **Shell mode** executes a POSIX-style shell subset.
- **REPL mode** evaluates Racket and magicsh s-expression APIs such as `define-sh`, `define-sh-lambda`, `sh-run`, and `require`.
- Press `C-t` to switch explicitly, or simply type `(` to enter REPL mode automatically.
- Both modes share the same session state:
  - `config-env`: variables, exports, command definitions, shell bindings, metadata;
  - `runtime-env`: cwd, previous cwd, `$?`, positional arguments, shell state, jobs;
  - `racket-context`: Racket namespace, required modules, local definitions, compile cache.

### 2. A layered, snapshot-able environment model

magicsh does not treat "the environment" as one mutable global table.

| Layer | Contents | In config snapshot? |
|---|---|---|
| `config-env` | command definitions, shell bindings, vars, exports, metadata, tombstones | **Yes** |
| `env` / `env-*` API | immutable `config-env` + canonical snapshot/digest | **Yes** (config only) |
| `runtime-env` | cwd, previous cwd, `$?`, positional args, shell state, fd table, job runtime | No |
| `racket-context` | Racket namespace, `require` records, local defs, compile cache | No |
| `effective-process-env` | derived child-process environment | No (computed) |
| `display-profile` | theme, prompt, keymap, input modes, UI command overrides | No |

This makes the following guarantees possible:

- `cd` changes only `runtime-env`; it does not dirty configuration or the host Racket process cwd.
- `export`, `unset`, and assignments change only `config-env`; they do not mutate the host process environment.
- `define-sh` and `bind-shell-command` are separate operations: definitions can be followed or explicitly captured.
- `set-command-doc!` / `remove-command-doc!` and `env-set-command-doc` / `env-remove-command-doc` manage a simple doc string inside command-spec meta, so docs travel with overlays and snapshots.
- `env-add` / `env-sub` are pure overlays; tombstones express deletion/unbinding.
- Duplicate-name overrides are allowed but reported as warnings across command definitions, shell bindings, variables/exports/meta, shell functions, aliases, and env composition/loading.
- `save-env` / `load-env` / `env-use` switch whole configuration snapshots without changing cwd, jobs, namespace state, or the host process environment.

See [Environment and Command Composition](docs/env-and-composition.md).

### 3. Commands are data; bindings are references

- `define-sh` stores a serializable `sh-def` source form, not a closure.
- `define-sh-lambda` lets an ordinary Racket function act as a command; return values are lifted automatically into stdout/status.
- `bind-shell-command` / `unbind-shell-command` expose definitions as shell names.
- Typed parameters support `string`, `integer`, `number`, `boolean`, `flag`, `path`, `(enum ...)`, `(list T)`, and `(maybe T)`, with aliases, defaults, required flags, positional binding, and repeated options.
- A shell binding defaults to a `def-ref` (follow redefinitions), while `capture-ref` freezes a specific `command-spec`.
- A binding that points to a removed definition fails clearly with status 127; it never silently falls through to an external program.

### 4. First-class shell computations

s-expression mode is not an afterthought; it is the same execution engine with explicit composition:

- `sh-cmd`, `sh-cmd*`
- `sh-seq`, `sh-and`, `sh-or`, `sh-not`
- `sh-group`, `sh-subshell`
- `sh-pipe`, `sh-bind`
- `make-comp`, `racket-command-comp`
- `sh-parse`, `sh-parse-ast`, `sh-quote`
- `sh-run`, `sh-run/string`, `sh-run/capture`

Key properties:

- All computations are lazy `sh-comp` values until executed.
- `sh-seq` / `sh-and` / `sh-or` / `sh-pipe` / `sh-bind` compose computations without inventing a second DSL.
- `sh-parse` is a bridge from shell surface syntax to the same `sh-comp` executor; parsing is pure and reads no environment.
- `sh-quote` safely quotes arbitrary values before inserting them into `sh-parse` placeholders.
- `sh-run/string` captures stdout and routes stderr to the active error port; `sh-run/capture` returns `(values status stdout stderr)`; `sh-run` returns status and threads session state through the normal execution boundary.

### 5. Prompt is a function over magicsh session context

A prompt is not a `PS1`-style template. It is a Racket function:

```racket
prompt-context -> prompt-output
```

`prompt-output` can be:

- a plain string;
- a `prompt-segment` with optional custom RGB foreground/background color and attributes;
- a list of strings and segments.

The API includes:

- **State readers**: `prompt-cwd`, `prompt-cwd-short`, `prompt-cwd-base`, `prompt-previous-cwd`, `prompt-previous-cwd-short`, `prompt-status`, `prompt-mode`, `prompt-shell-name`, `prompt-user`, `prompt-host`, `prompt-now`, `prompt-var`.
- **Combinators**: `prompt-text`, `prompt-concat`, `prompt-join`, `prompt-if`, `prompt-when`, `prompt-map`, `prompt-wrap`, `prompt-format`, `prompt-color`, `prompt-style`.
- **Styled pieces**: `prompt-rgb`, `prompt-segment`, theme role symbols such as `'accent`, `'muted`, `'prompt`, and custom RGB colors.
- **Installation**: `set-shell-prompt!`, `set-repl-prompt!`, `set-prompt!`.
- **Shell integration**: `prompt-run/string` captures a shell s-expression result synchronously without committing its state changes.

Prompt generators are closures stored in `racket-context` runtime state, not in `config-env` snapshots. A broken generator or invalid return type falls back to the built-in prompt instead of breaking the input area.

### 6. Pure functional UI core with injected capabilities

- `ui-state` is immutable; domain APIs return `(values state' context' exit-code)`.
- `ui-render` is pure: `(state, context) -> screen`.
- ANSI bytes are produced only at `output/sink.rkt`; UI colors are semantic `face` / `rgb` values.
- Host effects are injected through `ui-capabilities`, so the complete UI flow can run headlessly in tests.
- Bottom windows are unified and composable:
  - **completion**: shell commands/variables/files; REPL namespace/requires/local definitions/API/module paths;
  - **docs**: project builtins/sh-defs/project APIs, Racket local definitions and library docs, and `man(1)` pages;
  - **notices**: job Done/Stopped events and internal exceptions; ordinary shell/repl stderr still goes directly to the terminal.
- Input supports multiline editing, auto-pairing, history, syntax highlighting, selections, resize, and bracketed paste.

### 7. Linux-native process and signal backend

- Real OS pipes, `posix_spawn`, process groups, and `signalfd`.
- Unified child manager: foreground commands, jobs, docs helper, and capture subprocesses use explicit per-PID waiting.
- The main process blocks shell signals on all threads; helper work that might use third-party threads runs in a separate helper process.
- Foreground terminal handoff uses a lease that restores cooked mode and kernel echo for child programs, then returns to raw TUI mode.
- Job state lives in `runtime-env.extra`, never in configuration snapshots.

---

## API Composition at a Glance

### 1. Define a command, bind it, call it

```racket
;; REPL mode
(define greet
  (define-sh (greet (who string #:positional? #t))
    (sh-cmd "echo" (format "hello ~a" who))))

(bind-shell-command greet greet)
```

```sh
# Shell mode
greet world
# => hello world
```

### 2. Define a plain Racket command body

```racket
(define-sh-lambda (up (who string #:positional? #t))
  (string-upcase who))

(bind-shell-command up up)
```

```sh
up hello
# => HELLO   (status 0)

(define-sh-lambda (check (n integer #:positional? #t))
  (if (> n 0) 0 3))
(bind-shell-command check check)
```

### 3. Compose shell computations

```racket
(define task
  (sh-seq
   (sh-cmd "echo" "phase 1")
   (sh-and (sh-cmd "true")
           (sh-cmd "echo" "phase 2"))
   (sh-or  (sh-cmd "false")
           (sh-cmd "echo" "fallback"))))

(sh-run task)

;; Pipe computations and capture stdout
(sh-run/string
 (sh-pipe (sh-cmd "echo" "hello")
          (sh-cmd "tr" "a-z" "A-Z")))
;; => "HELLO\n"
```

Composition is ordinary Racket over lazy computations. This command branches
on a filesystem check, then pipes a search into `head`:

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

Higher-order combinators are just Racket functions over `sh-comp`. For
example, `retry` composes `sh-bind` recursively to retry any command:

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

### 4. Bridge shell syntax into s-expressions

```racket
(define-sh (search (pattern string #:positional? #t))
  (sh-parse
   "printf 'alpha\\nbeta\\n' | grep -F -- ~a"
   (sh-quote pattern)))

(bind-shell-command search search)
```

`sh-parse` is lazy: parse now, resolve variables/commands/env at execution time. Use `sh-quote` for untrusted values.

### 5. Build command packs and treat environments as values

An `env` contains vars, exports, command definitions, and shell
bindings. That means a whole command library can be built purely, saved to a
file, combined with other libraries, or subtracted without touching the
current session:

```racket
;; A reusable "ops" command pack, built purely from env-empty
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

;; Compose profiles as values (right side wins on conflicts).
;; env-empty is intentional for a reusable pack; merge packs with env-default
;; (or current-env) before env-use if you want to keep builtin commands.
(define base-env
  (env-add (env-empty)
           (env-set-exported-var (env-empty) "PROJECT" "magicsh")
           ops-pack))

(define debug-env
  (env-add base-env
           (env-set-exported-var (env-empty) "DEBUG" "1")
           (env-set-meta (env-empty) (hash 'debug-mode #t))))

;; Save/load profiles without changing the session
(save-env base-env  "/home/me/.config/magic/base.env")
(save-env debug-env "/home/me/.config/magic/debug.env")

;; Loaded envs are normal values: overlay, slice, subtract, then apply
(define merged
  (env-add (load-env "/home/me/.config/magic/base.env")
           (load-env "/home/me/.config/magic/debug.env")
           (current-env)))

(env-use merged)

;; Remove one binding or a whole definition using tombstones
(define minimal
  (env-sub (load-env "/home/me/.config/magic/base.env")
           'binding "release"))
(env-use minimal)

;; Extract just variables or just REPL command definitions
(define vars-only (env-ref-vars (load-env "/home/me/.config/magic/base.env")))
(define defs-only (env-ref-repl-func (load-env "/home/me/.config/magic/base.env")))
```

This is the heart of magicsh's env model: a command pack is data, `env-add`
composes packs, `env-sub` removes entries with tombstone semantics, and
`save-env` / `load-env` make those packs portable across sessions.

### 6. Compose a custom prompt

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
```

### 7. Compose everything in `boot-r`

```racket
;; ~/.config/magic/boot-r

(env-use (env-add (load-env "/home/me/.config/magic/env")
                  (current-env)))

(define greet
  (define-sh (greet (who string #:positional? #t))
    (sh-cmd "echo" (format "hello ~a" who))))
(bind-shell-command greet greet)

(set-shell-prompt!
 (prompt-concat
  (prompt-segment "magicsh" #:fg 'accent #:attrs '(bold))
  (prompt-text ":")
  (prompt-color (prompt-rgb 120 200 255) prompt-cwd-short)
  (prompt-text " $ ")))
```

---

## Quick Start

### Requirements

- Linux (process/signal/terminal backend uses Linux FFI)
- Racket (`racket` and `raco` available)
- `racket-tui` dependency:

```bash
raco pkg install racket-tui
```

- Interactive TUI requires stdin/stdout to be a TTY

### Build and run

```bash
racket build.rkt compile         # compile entry points and tests
racket build.rkt test            # compile + run all tests
racket build.rkt run-repl        # start the interactive TUI
racket build.rkt run             # headless custom-command walkthrough
racket build.rkt run-tui-demo    # scripted input driving the real TUI
racket build.rkt debug-tui-demo  # headless replay with per-step state
racket build.rkt clean           # remove compiled files
```

Direct entry points:

```bash
racket repl.rkt
racket demo/tui-demo.rkt
racket demo/debug-replay.rkt --screen
```

---

## Interactive UI

### Input modes

- **Shell mode**: default mode; executes the POSIX-style shell subset.
- **REPL mode**: press `C-t` to switch and lock REPL mode, or type `(` to enter automatically.
- Incomplete input (unclosed quotes, trailing pipe, unfinished control flow, unclosed `$(...)`) continues on the next line instead of failing immediately.
- `M-Enter` inserts a newline manually.
- History is kept separately for shell and REPL modes.

### Default key bindings

| Key | Action |
|---|---|
| `Enter` | Submit; continues multiline input when incomplete |
| `M-Enter` | Insert newline |
| `Tab` | Open shell completion when closed; otherwise insert indentation / accept completion |
| `C-t` | Toggle shell / REPL mode |
| `Up` / `Down` | Cursor motion; history recall on first/last line |
| `C-a` / `C-e` | Home / end |
| `C-k` / `C-u` | Kill to end / kill to start |
| `C-w d` | Close the focused or topmost bottom window |
| `C-o` | Open and focus completion |
| `C-d` / `C-x d` | Toggle docs window / query docs at cursor |
| `C-Up` / `C-Down` | Cycle focus between input and bottom windows |
| `C-g` / `Esc` | Cancel input or close the current window |
| `C-l` | Clear notices (toggle docs lock when docs is focused) |

The in-app docs window (`C-d`) contains the complete command/API documentation, including `magicsh-keys`.

### Completion and docs

- Shell completion: builtins, external commands, aliases, keywords, variables, PATH, files.
- REPL completion: session namespace symbols, current input local definitions/bindings, required module exports, Racket keywords, magicsh APIs, module paths.
- Docs lookup routes by target:
  - project builtins, `define-sh` definitions, shell functions, aliases, compositions, project API entries, and project topics;
  - current input and session-local Racket definitions and required module library docs;
  - external command `man(1)` pages.
- Completion, docs, and notices are all stackable bottom windows, not hard-coded special panels.

---

## Configuration and the magic directory

Startup scripts live under:

```text
~/.config/magic/boot        shell source; loaded first through run-source
~/.config/magic/boot-r      REPL source; loaded second through the full evaluator
~/.config/magic/config      reserved for future centralized config (not loaded yet)
```

- Both scripts modify only the current session, never the host Racket process cwd/env.
- Missing files are skipped silently; parse/evaluation errors go to stderr and startup continues.
- `boot` is intended for `export`, `alias`, shell functions, and `cd`.
- `boot-r` is intended for `define-sh`, automatic env loading, prompt generators, Racket definitions, and `require`.

Note: `env-use` replaces the whole `config-env`. To preserve settings from `boot`, merge them first with `env-add`, then call `env-use` on the result.

---

## Architecture Overview

```text
repl.rkt
  └─ app/boot.rkt               startup checks / signal policy / terminal lifecycle
      └─ app/repl-runner.rkt    assembles session + profile + initial UI state + lease
          └─ app/tui-loop.rkt   input pump / signalfd / docs wake / screen diff
              ├─ ui/core/*      immutable state + controller domain API
              ├─ ui/render/*    pure rendering: state + context -> screen
              ├─ ui/profile/*   display-profile: theme / prompt / keymap / modes
              └─ ui/apps/*      completion / docs / notices bottom windows

session = config-env + runtime-env + racket-context + host + io

exec/          explicit execution boundary: computation / forms / parse / runner / compile
env/           pure config-env / runtime-env / snapshot / diff / effective env
syntax/        lexer / parser / word expansion / arithmetic
posix/         POSIX patterns / options / alias / trap / getopts / builtins
repl/          Racket evaluator / define-sh / prompt API / sh-def-value
os/            unified child manager + Linux FFI (posix_spawn / pipe / signalfd)
jobs/          job table, reaping, fg/bg/wait/kill, async notices
tty/           raw/cooked termios, foreground lease, DSR cursor
output/        the single ANSI sink and screen-diff host
```

Core invariants:

- Only configuration operations produce a new `config-env`; observation commands do not dirty configuration.
- `runtime-env`, `racket-context`, and job runtime never enter configuration snapshots.
- `config-env` never stores executable closures; `sh-def` stores source and compiled handlers live in the session cache.
- Multi-stage pipelines and subshells isolate config/runtime changes; only status, effects, and shared job runtime return to the outer shell.
- The main process receives signals via `signalfd`; all main-process threads keep shell signals blocked; helper processes isolate risky libraries.
- UI rendering is pure; terminal writes, input, and leases are injected capabilities.

For the complete module map, data model, and boundaries, see [ARCHITECTURE.md](ARCHITECTURE.md).

---

## Documentation

- [User Tutorial: Build Your Own Command World](docs/tutorial.md)
  - progressive hands-on tutorial: from a repeated shell command to typed custom commands, command composition, and reusable env packs with `env-add` / `env-sub` / `save-env` / `load-env` / `env-use`
- [Shell Syntax Support](docs/shell-syntax.md)
  - quotes, expansions, redirections, pipelines, control flow, functions, builtins, options, job control, and explicit non-goals
- [Environment and Command Composition](docs/env-and-composition.md)
  - config-env / runtime-env / racket-context, env algebra, snapshots/load/save, `define-sh`, typed arguments, `sh-*` composition, `sh-parse`, prompt API, and startup configuration
- [ARCHITECTURE.md](ARCHITECTURE.md)
  - full architecture, module directory, invariants, process/signal/terminal design
- [demo/README.md](demo/README.md)
  - scripted demos and headless replay of the real TUI

---

## Tests

```bash
racket build.rkt test         # compile + full unit test suite
racket build.rkt test-unit    # run tests only
```

Coverage includes environment/snapshot boundaries, shell syntax and execution, REPL evaluation, typed argument binding, job control, completion, docs, prompt generators and RGB segments, UI input/rendering/window focus/notices/error routing, and headless session integration.
