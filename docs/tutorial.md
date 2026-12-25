# User Tutorial: Build Your Own Command World

This tutorial is the guided path for using magicsh as a user.  It starts with
a repeated shell command and gradually turns it into typed commands, composed
commands, and a reusable environment pack that you can add, subtract, save and
load at any time.

The goal is not to learn every internal module.  The goal is to understand the
few concepts that make magicsh different from a normal shell:

- definitions and shell names are separate;
- command arguments are typed declarations, not hand-parsed positional strings;
- commands are lazy `sh-comp` values composed with Racket;
- environments are immutable values you can inspect, overlay, save and restore;
- configuration (`config-env`) is separate from runtime state (`runtime-env`)
  and Racket state (`racket-context`).

Related references:

- [Environment and Command Composition](env-and-composition.md)
- [Shell Syntax Support](shell-syntax.md)
- [Architecture](../ARCHITECTURE.md)
- [Scripted demo](../demo/README.md)

---

## 0. Start the interactive session

```bash
racket repl.rkt
# or
racket build.rkt run-repl
```

You have one input area with two modes over the same session:

- **Shell mode** (default): POSIX-style shell syntax.
- **REPL mode**: Racket expressions and magicsh APIs.

Useful keys:

| Key | Action |
|---|---|
| `C-t` | Toggle shell / REPL mode |
| `(` typed at the start | Enter REPL mode automatically |
| `Tab` | Shell completion when closed; completion navigation when open |
| `C-o` | Open and focus completion |
| `C-d` | Toggle the docs window |
| `C-x d` | Query docs for the word under the cursor |
| `C-Up` / `C-Down` | Cycle focus between input and bottom windows |
| `C-w d` | Close the focused or topmost bottom window |
| `C-g` / `Esc` | Close docs/notices or cancel input |

You can explore built-in documentation in the docs window with names such as
`magicsh`, `magicsh-keys`, `magicsh-env`, `magicsh-repl`, `magicsh-syntax`,
`magicsh-prompt`, and the API names used below.

---

## 1. The mental model in five minutes

### 1.1 One session, two input modes

Shell mode and REPL mode are not two separate programs.  Both share one
session, and both execute through the same shell engine.

- Shell syntax is convenient for interactive commands, pipes, redirections,
  variables, and shell control flow.
- Racket / s-expression mode is convenient for typed command definitions,
  composition, inspection, and reusable configuration values.

### 1.2 Three layers you must keep separate

| Layer | Contents | Saved by config snapshots? |
|---|---|---|
| `config-env` / `env` | variables, exports, command definitions, shell bindings, options, metadata, tombstones | **Yes** |
| `runtime-env` | cwd, previous cwd, `$?`, positional args, shell state, jobs, fd table | No |
| `racket-context` | Racket namespace, `require` records, local defines, compile cache | No |

What this means in practice:

- `export FOO=bar` changes configuration (`config-env`).
- `cd /tmp` changes runtime state (`runtime-env`) only.
- `define-sh` stores a command definition in configuration (`config-env`),
  not a compiled closure.
- `(define x 10)` is an ordinary Racket definition in `racket-context`.
- `save-env` writes configuration only; it does not save cwd, jobs, or Racket
  definitions.

### 1.3 Definitions and shell names are separate

```racket
(define greet
  (define-sh (greet (who string #:positional? #t))
    (sh-cmd "echo" (format "hello ~a" who))))

(bind-shell-command "greet" greet)
```

- `define-sh` defines a command and binds the **REPL name** `greet` to a
  callable `sh-def-value`.
- `bind-shell-command` makes a **shell command name** point to it.

That separation is deliberate: definitions can be redefined, captured,
diffed, saved, and rebound without confusing "what the command is" with
"what the shell calls it".

### 1.4 Commands are lazy computations

`sh-cmd`, `sh-seq`, `sh-pipe`, `sh-bind`, and `sh-parse` build `sh-comp`
values.  Building a computation does not execute it.

Execute explicitly from REPL with:

```racket
(sh-run comp)
(sh-run/string comp)
(sh-run/capture comp)
```

When a command is invoked from shell mode, the shell execution boundary runs
it directly.

### 1.5 Environment values are immutable

In REPL mode, `(current-env)` returns an immutable `env` value.  Operations
like `env-add`, `env-sub`, `env-set-var`, and `env-bind-shell-command` return
a new env; they do not mutate the session.

Only `(env-use env)` applies an env value to the running session.

---

## 2. Step 1: feel the configuration/runtime split

Start in shell mode:

```sh
export TUTORIAL_PROJECT=magicsh
alias ll='ls -l'
cd /tmp
pwd
```

Now switch to REPL mode with `C-t` and inspect the session:

```racket
(env-print #:sections '(vars bind runtime) #:color? #f)
```

You should see that:

- `TUTORIAL_PROJECT` is configuration (an exported variable).
- `ll` is runtime shell state.
- `/tmp` is runtime state (cwd).
- The configuration snapshot contains the variable, but not cwd or aliases.

This distinction becomes important in section 6, when we save and switch
whole environments.

---

## 3. Step 2: turn a painful command into a typed command

### 3.1 Create a small notes file

In shell mode:

```sh
mkdir -p /tmp/magicsh-tutorial
printf 'alpha\nbeta one\nBETA two\ngamma\nbeta three\nbeta four\n' > /tmp/magicsh-tutorial/notes.txt
```

Now imagine you keep typing variations of:

```sh
grep -n -- 'beta' /tmp/magicsh-tutorial/notes.txt
grep -n -i -- 'beta' /tmp/magicsh-tutorial/notes.txt
```

The parts you actually vary are:

- the pattern: `beta`
- the file: usually `/tmp/magicsh-tutorial/notes.txt`
- whether to ignore case: `-i`
- how many lines to keep: default 3, sometimes 10

The rest (quoting, option placement, pipe to `head`) is repetition.

### 3.2 Define `findnote`

Switch to REPL mode and enter:

```racket
(define-sh (findnote
            (pattern string #:positional? #t)
            (file path #:positional? #t
                  #:default "/tmp/magicsh-tutorial/notes.txt")
            (ignore-case flag
                         #:aliases '("-i" "--ignore-case")
                         #:default #f)
            (limit integer
                   #:aliases '("--limit")
                   #:default 3))
  (sh-parse "grep -n ~a -- ~a ~a | head -n ~a"
            (if ignore-case "-i" "")
            (sh-quote pattern)
            (sh-quote (path->string file))
            limit))

(bind-shell-command "findnote" findnote)
```

What each part is:

- `define-sh`: magicsh macro.  Stores the command source in `config-env` and
  returns a callable REPL handle.
- `findnote`: your definition name and REPL variable.
- `pattern`, `file`, `ignore-case`, `limit`: **your parameter names**.
- `string`, `path`, `flag`, `integer`: magicsh type names.
- `#:positional?`, `#:default`, `#:aliases`: magicsh parameter keywords.
- `#:aliases '("-i" "--ignore-case")`: literal option tokens.
- `let` / `if` / `path->string`: ordinary Racket code.
- `sh-parse` / `sh-quote`: magicsh shell-syntax bridge.
- The string inside `sh-parse` is ordinary shell syntax with Racket `format`
  placeholders (`~a`).

### 3.3 How arguments bind

Typed parameters are option-style by default.  Add `#:positional? #t` to bind
from positional arguments instead.

| Parameter | Type | Binding |
|---|---|---|
| `pattern` | `string` | first positional argument, required |
| `file` | `path` | second positional argument, default `/tmp/magicsh-tutorial/notes.txt` |
| `ignore-case` | `flag` | option `-i` or `--ignore-case`; absent => `#f`, present => `#t` |
| `limit` | `integer` | option `--limit N`; default `3` |

Aliases are matched **literally**:

- alias `"-i"` matches only `-i` (and `-i=...` for flags);
- alias `"--ignore-case"` matches only `--ignore-case`;
- alias `"--limit"` matches only `--limit` (and `--limit=10`);
- no leading dash is added or removed automatically;
- if no alias is declared, the parameter name is used literally
  (`(limit integer)` matches `limit`, not `--limit`).

`flag` means a presence switch (`-i` => `#t`).  `boolean` is a value-taking
type (`--color true` / `--color=false`).

### 3.4 Use it from shell mode

Switch back to shell mode with `C-t`:

```sh
findnote beta
findnote beta -i
findnote beta -i --limit 10
findnote beta /tmp/magicsh-tutorial/notes.txt
```

The command body runs as a Racket function with bound values:

```racket
pattern     = "beta"
file        = #<path:/tmp/magicsh-tutorial/notes.txt>
ignore-case = #f or #t
limit       = 3 or 10
```

Then `sh-parse` formats its shell source and parses it into a lazy `sh-comp`.
For example:

```sh
findnote beta -i --limit 10
```

becomes:

```sh
grep -n -i -- beta /tmp/magicsh-tutorial/notes.txt | head -n 10
```

The user-supplied `pattern` and `file` are passed through `sh-quote` because
they can contain spaces, quotes, or shell operators.  `ignore-case` and
`limit` are internally controlled safe values (`"-i"`/`""` and an integer).

### 3.5 Discoverability: completion and docs

In shell mode:

- Type `find` and press `Tab`: the custom command `findnote` appears in shell
  completion.
- Type `findnote` and press `C-x d`: the docs window shows documentation
  generated from the stored definition source.
- `C-d` toggles the docs window; `C-Down` / `C-Up` cycle focus.

Custom commands are first-class shell citizens: completion, docs, `type`, and
help lookup all see the shell binding and its definition.

Generated docs come from the stored definition.  To add your own explanation,
use `set-command-doc!` with a shell name, definition symbol, or handle:

```racket
(set-command-doc! "findnote"
  (hash 'usage "findnote PATTERN [FILE] [-i] [--limit N]"
        'description "Search the tutorial notes with a default file and limit."
        'examples '("findnote beta -i --limit 10")))
```

The documentation is stored inside the command definition in `config-env`.
That means it is saved/loaded with env snapshots and changes when you switch
environments with `env-use`.  For an env value you are building or loading but
have not applied, use the pure `env-set-command-doc` function:

```racket
(define documented (env-set-command-doc (current-env) "findnote"
                                        "Search the tutorial notes."))
```

### 3.6 Definitions are data, not closures

`define-sh` stores source data:

```racket
(define-sh (findnote ...)
  ...)
```

The compiled handler is cached in `racket-context`, not stored in
`config-env`.  That is why definitions survive snapshots and can be saved as
part of an environment.

The tradeoff: a command body does not capture surrounding lexical variables
from a `let` outside the definition.  It can use:

- declared parameters;
- top-level REPL definitions / required modules;
- magicsh APIs;
- local `let` / internal helper functions inside the command body.

For per-invocation local helpers, put a single `let` expression in the body:

```racket
(define-sh (show (x string #:positional? #t))
  (let ([label (string-append "[" x "]")])
    (sh-cmd "echo" label)))
```

Remember: multiple body forms in `define-sh` become a `sh-seq` of
computations, not a sequence of Racket definitions.  Wrap local Racket helper
definitions inside one `let` expression.

---

## 4. Step 3: compose commands

### 4.1 Structured commands with `sh-cmd`

`sh-cmd` builds an argv directly and resolves the command name at execution
time through the current environment:

```racket
(sh-cmd "grep" "-n" "--" pattern file)
```

Because resolution happens at execution time, you can call other custom
commands with `sh-cmd`:

```racket
(sh-cmd "findnote" "beta")
```

### 4.2 A plain Racket command with `define-sh-lambda`

`define-sh-lambda` wraps an ordinary Racket body and lifts its return value:

| Return value | Result |
|---|---|
| `string` / `bytes` / `char` | written to stdout, status 0 |
| exact integer | exit status |
| `#t` / `#f` | status 0 / 1 |
| `void` | status 0 |
| `(values status output)` | write output, return status |
| `sh-comp` or `(ctx -> ctx status)` | executed as a computation |

Define a small Racket-side command:

```racket
(define-sh-lambda (notestats
                   (file path #:positional? #t
                         #:default "/tmp/magicsh-tutorial/notes.txt"))
  (let loop ([in (open-input-file file)] [bytes 0] [lines 0])
    (define b (read-byte in))
    (if (eof-object? b)
        (begin
          (close-input-port in)
          (format "bytes=~a lines=~a\n" bytes lines))
        (loop in (add1 bytes) (if (= b 10) (add1 lines) lines)))))

(bind-shell-command "notestats" notestats)
```

Use it:

```sh
notestats
notestats /tmp/magicsh-tutorial/notes.txt
```

Return output values rather than calling `display`/`printf` directly; return
output is routed through the command's IO capability.

### 4.3 Compose with `sh-seq`, `sh-cmd`, and `sh-bind`

`sh-bind` runs a computation, receives its status, and chooses the next
computation at execution time.  This is different from a Racket `if` evaluated
when the command body runs:

- Racket `if` over parameters chooses a computation before execution;
- `sh-bind` observes actual runtime status from a previous command.

Compose the custom commands:

```racket
(define-sh (notereport
            (pattern string #:positional? #t)
            (file path #:positional? #t
                  #:default "/tmp/magicsh-tutorial/notes.txt"))
  (let ([f (path->string file)])
    (sh-bind
     (sh-cmd "test" "-f" f)
     (λ (status)
       (if (zero? status)
           (sh-seq
            (sh-cmd "echo" (string-append "== " f " =="))
            (sh-cmd "notestats" f)
            (sh-cmd "findnote" pattern f))
           (sh-parse "echo ~a >&2; false"
                     (sh-quote (format "notereport: missing file: ~a" file))))))))

(bind-shell-command "notereport" notereport)
```

Run:

```sh
notereport beta
```

If the file exists, `notereport` runs `notestats` and `findnote`; if it is
missing, it writes to stderr and returns failure.

### 4.4 Computation combinator cheat sheet

| API | Purpose |
|---|---|
| `(sh-cmd "prog" arg ...)` | direct argv command |
| `(sh-cmd* "prog" thunk ...)` | evaluate argument thunks at construction |
| `(sh-seq c ...)` | sequential; status of last |
| `(sh-and c ...)` | stop on first failure |
| `(sh-or c ...)` | stop on first success |
| `(sh-not c)` | invert status |
| `(sh-pipe c ...)` | pipeline stages |
| `(sh-group c)` / `(sh-subshell c)` | grouping / isolated subshell |
| `(sh-bind c (λ (status) next-c))` | runtime status dispatch |
| `(sh-parse "...")` | shell source string -> lazy `sh-comp` |
| `(sh-quote value)` | safely quote one shell word |
| `(make-comp proc)` | raw `sh-ctx -> (values sh-ctx status)` computation |
| `(racket-command-comp thunk)` | lift a Racket thunk result |

### 4.5 Recursion and higher-order composition

`sh-comp` is a normal Racket value, so ordinary higher-order functions work:

```racket
(define (retry n comp)
  (sh-bind comp
           (λ (status)
             (cond
               [(zero? status) (sh-cmd "true")]
               [(<= n 1)       (sh-cmd "false")]
               [else           (retry (sub1 n) comp)]))))

(define-sh (wait-for-file (path path #:positional? #t))
  (retry 3 (sh-cmd "test" "-f" (path->string path))))
```

For self-recursion, the shell binding is resolved at execution time:

```sh
countdown() {
  if [ "$1" = "0" ]; then
    echo done
  else
    echo "$1"
    countdown "$(( $1 - 1 ))"
  fi
}
countdown 2
```

Or inside a `define-sh` body, invoke the shell-bound name with `sh-cmd`:

```racket
(define-sh (countdown (n integer #:positional? #t))
  (if (= n 0)
      (sh-cmd "echo" "done")
      (sh-seq
       (sh-cmd "echo" (number->string n))
       (sh-cmd "countdown" (number->string (sub1 n))))))
(bind-shell-command "countdown" countdown)
```

Do not build recursive computations eagerly at construction time; use
`sh-bind` or dispatch through shell bindings so recursion happens at execution
time.

---

## 5. Step 4: treat environments as values

In REPL mode, `(current-env)` returns a `config-env` snapshot wrapped as an
`env` value.  All `env-*` operations are pure: they return a new env and never
change the session until you call `env-use`.

### 5.1 Inspect and slice

```racket
(env-print (current-env) #:sections '(vars repl bind) #:color? #f)
```

Useful readers:

```racket
(env? e)
(env=? a b)
(env-digest e)

(env-ref e 'vars)
(env-ref e 'binding "findnote")
(env-ref-vars e)        ; vars + exports
(env-ref-repl-func e)   ; sh-def definitions
(env-ref-shell-func e)  ; shell bindings + definitions
```

### 5.2 Add and subtract: `+env` / `-env`

`env-add` is a right-biased overlay: values on the right win.

```racket
(define base
  (env-add (current-env)
           (env-set-exported-var (env-empty) "TUTORIAL_TAG" "v1")))
```

`env-sub` removes entries using tombstones:

```racket
(env-sub base 'var "TUTORIAL_TAG")
(env-sub base 'binding "notereport")
(env-sub base 'defs 'notereport)
(env-sub base 'meta)
```

Tombstones are important: they express "explicitly removed", so overlaying an
old environment later does not resurrect a deleted entry.

### 5.3 Modify one entry

```racket
(env-set-var e "FOO" "bar")
(env-unset-var e "FOO")
(env-set-exported-var e "FOO" "bar")
(env-unexport e "FOO")

(env-define-sh e '(hello (who string #:positional? #t))
               '(sh-cmd "echo" (format "hello ~a" who)))
(env-bind-shell-command e "hello" 'hello)
(env-unbind-shell-command e "hello")
```

Notice that `env-define-sh` takes quoted source data, exactly what is stored
in the snapshot.  `define-sh` is the convenient REPL macro; `env-define-sh` is
the pure environment-value builder.

### 5.4 Build a reusable command pack

```racket
(define greet-pack
  (let* ([e0 (env-empty)]
         [e1 (env-define-sh e0
                            '(hello (who string #:positional? #t))
                            '(sh-cmd "echo" (format "hello ~a" who)))]
         [e2 (env-bind-shell-command e1 "hello" 'hello)])
    e2))

(env-use (env-add (current-env) greet-pack))
```

Now `hello world` works in shell mode.  The pack is just data: it can be
saved, loaded, combined with another pack, or subtracted again.

### 5.5 Save, load, and switch anytime

```racket
(define saved
  (env-add (current-env)
           (env-set-exported-var (env-empty) "TUTORIAL_TAG" "pack-v1")))

(save-env saved "/tmp/magicsh-tutorial/env.rktd")
```

Change the session:

```racket
(env-use (env-set-exported-var saved "TUTORIAL_TAG" "edited"))
```

Shell:

```sh
echo "$TUTORIAL_TAG"
# edited
```

Restore the saved env:

```racket
(env-use (load-env "/tmp/magicsh-tutorial/env.rktd"))
```

Shell:

```sh
echo "$TUTORIAL_TAG"
# pack-v1
findnote beta
```

Important semantics:

- `save-env ENV PATH` saves a specific env.
- `save-env PATH` saves the current session env.
- `load-env PATH` loads and validates the file but **does not** apply it.
- `env-use ENV` replaces the current session's `config-env` as a whole.
- `env-use` does **not** change cwd, `$?`, jobs, or Racket definitions.
- `env-add` is right-biased.  To let a loaded env override current settings,
  put it on the right:
  `(env-use (env-add (current-env) (load-env path)))`.
  To let current settings win:
  `(env-use (env-add (load-env path) (current-env)))`.

### 5.6 Auto-load a base environment at startup

In `~/.config/magic/boot-r`:

```racket
(env-use (env-add (load-env "/home/me/.config/magic/base.env")
                  (current-env)))
```

This loads the base command packs and then overlays the current session's
settings on top, so boot-time settings win on conflicts.

---

## 6. Step 5: prompts and the rest of the user surface

Prompt generators are Racket functions:

```text
prompt-context -> string | prompt-segment | list of those
```

Example for `~/.config/magic/boot-r`:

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
(set-repl-prompt! (prompt-format "magicsh(repl)> "))
```

Prompt generators live in `racket-context`, not in `config-env` snapshots.

---

## 7. The design core in one page

If you remember only five ideas, remember these:

1. **Configuration is data.**
   `config-env` contains variables, exports, definitions, bindings, options,
   and tombstones.  It is pure, inspectable, and snapshot-able.

2. **Runtime state is separate.**
   `cd`, `$?`, jobs, shell state, and positional arguments live in
   `runtime-env` and never enter configuration snapshots.

3. **Racket state is separate.**
   Namespaces, `require` records, compiled handlers, and prompt generators
   live in `racket-context` and are not snapshotted.

4. **Definitions are stored as source, bindings are references.**
   `define-sh` stores a serializable `sh-def`.  `bind-shell-command` creates a
   shell name that points to a definition (`def-ref`) or captures a specific
   version (`capture-ref`).  This is why commands survive save/load.

5. **Execution is an explicit boundary.**
   `sh-comp` values are lazy.  `sh-run` executes from s-expressions; shell
   input executes through the normal shell boundary.  `sh-parse` is only a
   syntax bridge from shell source to the same `sh-comp` engine, not a second
   interpreter.

---

## 8. Common pitfalls

- **`define-sh` does not create a shell command.**  Call
  `bind-shell-command` too.
- **REPL calls are lazy.**  `(findnote "beta")` returns a `sh-comp`; use
  `(sh-run (findnote "beta"))` or shell mode after binding.
- **Aliases match literally.**  Declare `#:aliases '("--limit")` to accept
  `--limit`; parameter name `limit` alone matches only `limit`.  Use `--` to
  end option parsing when a positional value looks like an option.
- **`flag` vs `boolean`.**  `flag` is a presence switch; `boolean` takes a
  value such as `true`/`false`.
- **Use `sh-quote` for dynamic shell text.**  `sh-parse` placeholders use
  Racket `format`; values inserted into shell source must be quoted when they
  can contain spaces or shell operators.
- **Multiple `define-sh` body forms become `sh-seq`.**  Wrap local Racket
  helper definitions inside one `let`.
- **`env-use` replaces all configuration.**  Merge with `env-add` first if you
  want to preserve parts of the current env.
- **Snapshots do not include cwd, jobs, Racket definitions, or prompts.**
- **Shell syntax still has a boundary.**  Use `sh-parse` for redirections,
  heredocs, shell control flow, and complex word expansion; use structured
  `sh-cmd` / `sh-seq` / `sh-bind` for compositions that benefit from Racket
  values and control flow.

---

## 9. Where to go next

- Read [Environment and Command Composition](env-and-composition.md) for the
  complete env algebra, typed argument rules, and composition reference.
- Read [Shell Syntax Support](shell-syntax.md) for the implemented POSIX subset
  and explicit non-goals.
- Run the scripted tutorial demo:
  `racket demo/tui-demo.rkt` or `racket build.rkt run-tui-demo`.
- Inspect built-in docs from the TUI with `C-x d` on names like `define-sh`,
  `sh-parse`, `env-add`, `env-sub`, `load-env`, and `prompt-concat`.
