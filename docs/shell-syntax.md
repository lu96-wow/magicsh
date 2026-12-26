# Shell Syntax Support

magicsh parses shell input with its own POSIX-oriented syntax layer:

```text
shell source
  → lexer / parser (syntax/)
  → AST (ast/)
  → transform (exec/transform.rkt)
  → sh-comp computation
  → executor (exec/runner.rkt + pipeline/process backend)
```

Shell syntax and s-expression mode share the same execution engine and the same `session`; there is no second hidden shell interpreter. Unsupported syntax fails at parse time instead of being accepted under an implicit dialect.

> Related pages: [README](../README.md) · [Environment and Command Composition](env-and-composition.md) · [Architecture](../ARCHITECTURE.md)

---

## 1. Lexing, Quoting, and Comments

Supported:

- Single quotes `'...'`: full literal, no expansion.
- Double quotes `"..."`: allow parameter expansion, command substitution, and arithmetic expansion while preserving whitespace.
- Backslash escapes `\` and line continuation.
- ANSI-C quoting `$'...'` with escapes such as `\n`, `\t`.
- `#` comments from a word boundary to end of line.
- Operators/reserved words: `|`, `|&`, `;`, `&`, `&&`, `||`, `!`, `{ }`, `( )`, `if`, `then`, `elif`, `else`, `fi`, `for`, `while`, `until`, `do`, `done`, `case`, `in`, `esac`, `function`.

Examples:

```sh
echo 'literal $HOME'            # literal $HOME
echo "home=$HOME"               # expand variable
echo $'line1\nline2'            # ANSI-C escapes
printf 'a\nb\n' | cat           # printf + pipe
```

In the interactive UI, incomplete input (unclosed quotes, trailing pipe, unfinished `if/for/$(...)`) triggers multiline continuation instead of an immediate error.

---

## 2. Lists, Pipelines, and Grouping

### Lists and logic

| Syntax | Meaning |
|---|---|
| `cmd1 ; cmd2` | sequential execution |
| newline / `;` | command list separators |
| `cmd &` | run one command line (pipeline or `&&`/`||` list) in background |
| `cmd1 && cmd2` | run `cmd2` if `cmd1` status is 0 |
| `cmd1 \|\| cmd2` | run `cmd2` if `cmd1` status is non-zero |
| `! cmd` | logical negation of status |
| `{ ...; }` | group in current shell state |
| `( ... )` | subshell with isolated config/runtime changes |

### Pipelines

- `a | b`: stdout feeds the next stage.
- `a |& b`: stdout and stderr feed the next stage.
- Builtins, shell functions, and external commands can be mixed in a pipeline:
  ```sh
  echo hello | tr a-z A-Z
  printf 'a\nb\n' | grep -F -- b
  ```
- On the default Linux backend, pipelines use real OS pipes, `posix_spawn`, and process groups. A sequential fallback exists for hosts without the full process-ops backend (mainly tests/restricted hosts); both backends share the same stage expansion, redirection, assignment/special-builtin, and exit-status rules. Background lines on the sequential fallback are restricted-host detached threads and are not added to the job table (`$!`, `jobs/fg/bg/wait` require the process backend).
- On the default Linux backend, a background line that is not a plain external pipeline runs in a dedicated shell **worker OS process** (`exec/worker-main.rkt`) with its own pgroup and serialized shell AST/config/runtime/fd table. This supports compound commands, shell functions, builtins, redirections, and `a && b &` asynchronously. Arbitrary in-process Racket closures cannot cross the process boundary and are rejected instead of silently running inline.

> Pipeline stages and subshells isolate config/runtime changes. Their status, effects, and shared job runtime return to the outer shell.

---

## 3. Redirections

| Syntax | Meaning |
|---|---|
| `> file` / `>| file` | truncate/overwrite; `>|` bypasses noclobber |
| `>> file` | append |
| `< file` | input |
| `<> file` | open read/write |
| `2> file` | redirect arbitrary fd |
| `2>&1` / `>&2` | duplicate/merge fds |
| `&> file` / `&>> file` | redirect stdout + stderr together |
| `<< EOF` / `<<- EOF` | heredoc / heredoc with leading tabs stripped |
| `<<< word` | here-string |

Examples:

```sh
echo hi > out.txt
echo more >> out.txt
cat < out.txt

{ echo a; echo b; } > group.txt
nosuchcmd 2> err.txt
echo oops 1>&2
echo err 1>&2 &> both
cat <<EOF
hello $USER $(echo ok)
EOF
cat <<'EOF'
raw $USER
EOF
cat <<< "here string"
```

- An unquoted heredoc delimiter performs variable/command expansion; `<<'EOF'` keeps literal text.
- `exec >file` / `exec 3>file` with no command persists the fd table in shell state for subsequent commands.
- Redirection paths resolve against runtime cwd; the host Racket process cwd is untouched.

---

## 4. Expansions

### Parameter expansion

Supported:

- `$var`, `${var}`
- Default/alternate/error/assign forms:
  - `${var:-default}` / `${var-default}`
  - `${var:=default}` / `${var=default}`
  - `${var:?message}` / `${var?message}`
  - `${var:+alt}` / `${var+alt}`
- Length: `${#var}`
- Prefix/suffix trimming: `${var#pat}`, `${var##pat}`, `${var%pat}`, `${var%%pat}`
- Substring: `${var:offset:length}`
- Special parameters: `$?`, `$#`, `$@`, `$*`, `$0`, `$$`, `$!`, `$-`
- Positional parameters: `$1`, `$2`, `${10}`
- Quoting differences: `"$@"` preserves separate fields, `"$*"` joins with the first IFS character; unquoted forms undergo IFS field splitting.
- Unquoted expansions undergo IFS splitting, then glob/tilde expansion.

Examples:

```sh
x=hello.wor
echo ${x:-none}:${y:-def}:${#x}
echo ${x%.*}:${x%%.*}:${x#*.}:${x##*.}:${x:1:3}

set -- one two 'three four'
echo "$#:$1:$2:$3"
for a in "$@"; do echo "<$a>"; done

IFS=:
z='a::b'
set -- $z
echo $#:$1:$2:$3
```

### Command substitution and arithmetic

- `$(...)` and backticks `` `...` `` can be nested.
- Command substitution runs in an isolated subshell; variable/cd changes inside do not leak.
- Arithmetic expansion: `$((...))` and `$[...]`.
- Arithmetic command: `((expr))`, whose status depends on the expression result.
- C-style arithmetic for: `for ((init; cond; update)); do ...; done`.
- Common C-like operators, conditionals, assignment, and increments are supported; assigned variables are written to `config-env` vars.

```sh
echo $(echo hi)-`echo bye`
echo $(echo $(echo deep))
X=old
echo $(X=new; echo $X)
echo $X                          # still old

echo $((1+2*3)) $[4+5] $((1 ? 2 : 3))
x=1
((x+=4))
echo $? $x                       # 0 5
for ((i=0; i<4; i++)); do echo $i; done
```

> Bash extensions such as `${var/pat/repl}`, `${!var}`, and `${var@Q}` are not supported and produce explicit errors.

### Globs, tilde, and POSIX patterns

- Unquoted glob: `*`, `?`, `[...]`, including POSIX character classes such as `[[:alpha:]]`, `[[:digit:]]`, `[[:space:]]`.
- Quotes prevent glob and tilde expansion:
  ```sh
  echo *.txt        # expanded
  echo '*.txt'      # literal
  echo ~            # HOME
  echo ~/a.txt
  ```
- `case` and the `#`/`%` parameter operators use the same POSIX pattern matcher.
- Tilde, glob, and path resolution use runtime cwd and inherited environment, not the host Racket `current-directory`.

### Assignment semantics

- Standalone assignment `FOO=bar` writes `config-env` vars:
  ```sh
  FOO=bar
  echo $FOO
  ```
- Prefix assignment `FOO=bar cmd` is a temporary overlay for that command only; it does not remain in `config-env`:
  ```sh
  FOO=bar echo $FOO         # expansion happens before temporary binding: empty line
  FOO=bar sh -c 'echo $FOO' # child process sees bar
  ```
- With `set -a` (allexport), subsequent assignments are automatically exported.

---

## 5. Control Flow and Functions

### Conditionals and loops

- `if ... then ... elif ... then ... else ... fi`
- `for name in words; do ...; done`
- `for name; do ...; done` (iterate positional parameters)
- `for ((init; cond; update)); do ...; done`
- `while ...; do ...; done`
- `until ...; do ...; done`
- `case word in pat1|pat2) ...;; *) ...;; esac`
- `break [n]`, `continue [n]`, `return [status]`

```sh
if test 1 = 1; then
  echo yes
else
  echo no
fi

for x in foo bar baz; do
  case $x in
    f*) echo F;;
    bar|baz) echo B;;
  esac
done

count=0
while read line; do
  count=$((count+1))
  echo "$count:$line"
done <<EOF
one
two
EOF
```

### Functions

Both forms are supported:

```sh
greet() {
  echo "hello $1"
}

function bye {
  echo "bye $1"
}
```

- A function definition is stored as a command definition in `config-env` and bound to its shell name.
- Function calls use temporary positional parameters and restore the outer `$1...` after returning.
- `return` exits only the current function and preserves its status.
- Function bodies are serializable AST data and survive env snapshots; compiled handlers live in the `racket-context` cache.

### `source` / `.` / `eval`

- `source FILE [ARG...]` / `. FILE [ARG...]`: execute a script in the current session with temporary positional args, then restore the outer args.
- Variable, function, and `cd` changes follow normal session rules.
- `eval ARGS...`: join arguments with spaces into shell source and execute in the current session.

---

## 6. Builtins

### Basics and state

| Command | Description |
|---|---|
| `:` / `true` / `false` | no-op / status 0 / status 1 |
| `echo [-n] ...` | print arguments separated by spaces |
| `pwd` | print runtime cwd |
| `cd [DIR\|-]` | update runtime cwd/previous-cwd only |
| `export [NAME[=VALUE]...]` | mark variables exported and store in config-env |
| `unset [-v\|-f] NAME...` | tombstone remove variable/export or unbind shell function |
| `readonly [NAME[=VALUE]...]` | set read-only variables (metadata survives snapshots) |
| `set [options] [-- args...]` | print variables / set options / set positional args |
| `shift [N]` | discard first N positional params |
| `exit [status]` | exit the session, running EXIT trap |
| `exec [CMD...]` | without CMD persist fd table; with CMD replace process image |

`set` options:

- `-a` allexport
- `-e` errexit
- `-u` nounset
- `-n` noexec (parse but do not execute following commands)
- `-f` noglob
- `-C` noclobber
- `-x` xtrace (write expanded commands/assignments to stderr using `PS4`)
- `-m` monitor mode (accepted/recorded)
- `-o pipefail`
- `-o warn-overrides` (default on; warns when a shell name/variable/alias/function is overwritten, including loop and read/getopts assignments; `set +o warn-overrides` explicitly silences these warnings)

### Tests, formatting, and arguments

| Command | Description |
|---|---|
| `test EXPR` / `[ EXPR ]` | file/string/integer predicates and logic |
| `printf FORMAT [ARG...]` | formatted output and escapes |
| `read [-r] [VAR...]` | read a line from stdin, split with IFS, assign variables; `-r` disables backslash escapes |
| `getopts OPTSTRING VAR [ARG...]` | parse options and maintain `OPTARG` / `OPTIND` / getopts cursor |
| `umask [MODE]` | inspect/set runtime umask |
| `times` | basic POSIX times reporting |

### Command resolution, aliases, traps, and jobs

| Command | Description |
|---|---|
| `command [-p] [-v\|-V] ...` | bypass shell functions or report resolution info |
| `type NAME...` | describe command resolution category/path/definition |
| `hash [-r] [NAME...]` | inspect/maintain runtime command hash table |
| `alias [NAME[=VALUE]...]` | inspect/set runtime aliases |
| `unalias [-a] NAME...` | remove aliases |
| `source` / `.` / `eval` | execute shell code in the current session |
| `trap [ACTION] COND...` / `trap -l` / `trap -p` | manage traps; EXIT plus `HUP/INT/QUIT/TERM/USR1/USR2` dispatch |
| `cmd &` | start one command line / AND-OR list in background |
| `jobs [-l\|-p] [JOB...]` | list background/stopped jobs; `-l` includes PID, `-p` lists leader PID only |
| `fg` / `bg` | move jobs foreground/background |
| `wait [PID\|%JOB...]` | wait for jobs/PIDs; bare numbers are PIDs, `%N` is a job id; no operands returns 0 |
| `kill [-s SIGNAL\|-SIGNAL] PID\|%JOB...`, `kill -l [STATUS]` | send signals / list or decode signal names |

Notes:

- Alias expansion covers simple-command first words, not full bash-style lexical alias expansion.
- `trap` executes EXIT actions at command/session exit boundaries.  Signal traps for `HUP`, `INT`, `QUIT`, `TERM`, `USR1`, and `USR2` are dispatched cooperatively at safe points (command boundaries, loop iterations, foreground/job waits) through the shell signalfd loop, never through Racket signal handlers.
- While waiting for a foreground pipe/job, a trapped signal is recorded and its action runs after the foreground job completes (POSIX timing); `wait` is interruptible and reports `128+signo` before running the trap action.  Trap actions run in the current shell context and preserve `$?` unless they call `exit`.
- `trap '' SIG` marks the signal ignored; external children and background shell workers inherit the ignored disposition.  Caught traps reset to default in subshells, while ignored traps remain ignored.
- Signals outside the trap whitelist (`KILL`, `STOP`, fatal fault signals, `PIPE`, `CHLD`, `WINCH`, timer signals, job-control stop signals) are rejected by `trap` with an explicit error because they conflict with Racket runtime or shell job-control ownership.
- In the interactive TUI, OS-delivered trapped signals are handled at the idle loop too; `Ctrl-C` in raw mode remains a UI key event rather than `SIGINT`. During long Racket REPL evaluation signals stay pending until the next shell/TUI safe point (trap actions are never injected as asynchronous Racket breaks).
- `hash`, `alias`, `trap`, `umask`, `set` options, and getopts cursor live in `runtime-env.shell-state`, not in configuration snapshots.
- Job state lives in `runtime-env.extra` job runtime, not in configuration snapshots.

---

## 7. Configuration, Runtime, and Snapshots

Shell commands affect the layered environment in clear ways:

- **Observation commands** (`echo`, `pwd`, `true`, `false`, `test`, external commands): `config-env` unchanged; only `$?` (and command effects) change.
- **Configuration operations** (`export`, `unset`, standalone assignment, `read`, `readonly`, function definitions): update `config-env`.
- **Runtime operations** (`cd`, `set`, `shift`, `alias`, `trap`, `umask`, `hash`, job control, fd table): update only `runtime-env`.
- **Subshells / pipeline stages**: config/runtime changes are isolated; status, effects, and shared job runtime return to the outer shell.
- **Host process**: Racket's `current-directory` and process environment are never modified; child processes receive the derived `effective-process-env` and runtime cwd.

```sh
cd /tmp
pwd                  # /tmp; config-env unchanged

export EDITOR=vim    # config-env changes; runtime cwd unchanged

(
  X=sub
  cd /
)                    # isolated; outer X and cwd unchanged
```

---

## 8. Explicit Non-Goals

magicsh targets POSIX-style shell usage; features that conflict with the pure sync computation model or offer low value are explicitly excluded:

| Non-goal | Reason |
|---|---|
| Arrays, associative arrays, `mapfile`/`readarray`, namerefs | `config-env` is a flat string variable table with serializable snapshots |
| Bash/ksh parameter replacement `${var/pat/repl}`, `${!var}`, `${var@Q}` | non-POSIX; currently explicit errors |
| `[[ ... ]]`, `=~` | use POSIX `test`/`[` + `case` |
| Process substitution `<(...)` / `>(...)`, `coproc` | conflicts with synchronous `sh-comp` and lifecycle invariants |
| Full lexical alias expansion | simple-command first-word alias only |
| Backgrounding arbitrary in-process Racket closure handlers | shell worker jobs only cross the process boundary as serializable AST/config/runtime data |
| `local` / function-local scopes | not required by POSIX; variable table is flat |
| `select`, `time`, brace expansion, `shopt`, full `set -o` | keep syntax/option surface stable |
| zsh extensions (`**`, glob qualifiers, multios, ...) | not supported |
| `ulimit`, precise `times` CPU accounting | outside current goals |

When you need these capabilities, use Racket / the magicsh API in REPL mode, or bridge existing shell snippets through `sh-parse` into the same execution engine.

---

## 9. Quick Verification Examples

```sh
# Parameter expansion + IFS
x=hello.wor
echo ${x:-none}:${#x}:${x%.*}:${x##*.}:${x:1:3}

# Pipeline + redirection + heredoc
printf 'alpha\nbeta\n' | grep -F beta > result.txt

# Function + case + arguments
function pick {
  case $1 in
    a|b) echo "AB:$1";;
    *) echo other;;
  esac
}
pick b

# Subshell isolation
X=old
(X=new; cd /; echo $X; pwd)
echo $X; pwd

# Job control
sleep 1 &
jobs
wait
```

For env snapshots, command definitions, typed arguments, s-expression composition, and prompt generators, see [Environment and Command Composition](env-and-composition.md).
