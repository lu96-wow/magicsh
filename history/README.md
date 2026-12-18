# magicsh

Refactored Racket shell REPL with explicit functional/imperative boundaries and
all Linux FFI isolated under `magicsh/os/linux/`.

设计讨论稿见 [`DESIGN.md`](../DESIGN.md)：函数式可快照环境、`define-sh` 命令定义与组合、显示面/操作抽象。

## Layout

```text
main.rkt                       # thin entry -> magicsh/app/boot.rkt

config/
  main.rkt                     # composable aggregate loaded by the runner
  prompt.rkt                   # styled shell/sexp prompt configuration
  builtins.rkt                 # builtin command table composition/overrides
  keymap.rkt                   # layered per-input-mode key bindings

magicsh/
  global-state.rkt             # process-wide work-path/env/status snapshot
  app/
    boot.rkt                   # signal policy, terminal lifecycle, cleanup
    runner.rkt                 # assemble lease/runtime/sexp evaluator
    loop.rkt                   # input pump + signalfd + REPL event loop
    effects.rkt                # effect interpreter
    input-pump.rkt             # one-shot armed read-event thread
    job-notices.rkt            # Done/Stopped async job notices

  repl/
    effects.rkt                # effect and synthetic event values
    state.rkt                  # pure REPL state machine

  editor/
    model/{text,point,document,selection}.rkt
    model.rkt                  # public aggregate editor model API
    command.rkt state.rkt
    keymap.rkt                 # flat + layered keymaps, C-/M- chord specs
    edit.rkt motion.rkt indent.rkt
    commands.rkt dispatch.rkt
    syntax/                    # pure syntax/role layer (no faces, no ANSI)
      bracket-roles.rkt        # shared bracket depth/glyph/match vocabulary
      word-color.rkt           # stable djb2 same-word roles
      racket-keywords.rkt      # Racket keyword categories
      scan-common.rkt          # cursor match / role vector plumbing
    sexp-scan.rkt              # s-exp bracket + syntax + word scanner
    shell-scan.rkt             # shell bracket + syntax scanner

  ui/
    styled.rkt geometry.rkt viewport.rkt panel.rkt
    frame.rkt workspace.rkt op.rkt
    syntax-theme.rkt           # role layers -> semantic faces (pure)
    sexp-theme.rkt shell-theme.rkt
    prompt.rkt                 # prompt config + racket-tui ANSI/ops -> faces
    buoy/{state,view,plans,event}.rkt

  render/
    sink.rkt                   # semantic op IR -> ANSI bytes

  tty/
    terminal.rkt               # explicit main-screen terminal session
    lease.rkt                  # raw/cooked handoff + DSR cursor query

  os/linux/
    ffi.rkt                    # shared libc FFI plumbing
    termios.rkt                # Linux termios snapshot/raw state
    fd.rkt                     # fd flags, pipe2, close, fd->port
    process.rkt                # posix_spawnp, file actions, waitpid, pgrp
    signal.rkt                 # blocked signals + signalfd monitor

  shell/
    syntax/{ast,lexer,parser,expand,pattern}.rkt
    context.rkt state.rkt env.rkt io.rkt command.rkt registry.rkt
    control.rkt signals.rkt foreground.rkt
    builtins/{core,test,job-control,registry}.rkt
    jobs/{table,select,reap,operations}.rkt
    exec/{expand,resolve,stage,display,builtin-stage,fd-bridge,
          computation,transform,pipeline,program,adapter}.rkt
    sexp/{status,forms,redirect,run,job-api,deps,namespace,evaluator,api}.rkt

tests/
  unit/test-*.rkt
```

## Boundaries

- `os/linux/*` is the only place that uses `ffi/unsafe` / libc.
- `tty/*` owns terminal lifecycle, raw/cooked transitions, and DSR.
- `app/*` is the only layer gluing terminal, signals, REPL state, and shell.
- `editor/*`, `ui/*`, `render/*`, `repl/*` are pure data/transformation layers.
- Shell execution is split into syntax, state/env, command registry, builtins,
  jobs, exec pipeline, and s-exp API/evaluator modules.
- Shell syntax is surface syntax only (`syntax/`). `exec/transform.rkt` lowers
  it to first-class computations (`exec/computation.rkt`) over an explicit
  immutable `sh-ctx` (`context.rkt`). Racket forms (`if`, `let`, `lambda`,
  `apply`) are the control-flow/composition layer; `sh-bind` is a macro sugar.
- `exec/stage.rkt` plans low-level stages; `exec/pipeline.rkt` runs leaf
  simple/direct commands, external processes, pipes, and job control;
  `exec/display.rkt` only renders readable command/job descriptions.
- `sexp/forms.rkt` constructs first-class shell computations (`sh-cmd`,
  `sh-pipe`, `sh-seq`, ...), `sexp/redirect.rkt` composes redirections, and
  `sexp/run.rkt` is the explicit execution boundary (`sh-run`).
- `shell/sexp/api.rkt` and `editor/model.rkt` are intentional public aggregate
  APIs, not compatibility shims.

## Input modes

Input mode is modeled as mode + lock flag:

- **shell**: on content edits, a first non-whitespace `(` auto-promotes to
  unlocked s-exp mode
- **s-exp (unlocked)**: follows the buffer; removing the leading `(` (or
  clearing input) auto-reverts to shell
- **s-exp (locked)**: set by **Ctrl+T** from shell; ignores buffer content
  (bare `a`, deleted `(`) and only **Ctrl+T** returns to shell
- **Ctrl+T** always toggles: shell -> locked s-exp, any s-exp -> shell

Toggling itself does not re-derive mode, so Ctrl+T to shell does not bounce back
on an existing leading `(`. Auto derivation runs only after text content
changes or input resets. s-exp mode enables multi-line input and
balanced-Enter gating; the prompt reflects the current mode and switching
preserves the draft.

Enter on an incomplete shell line or in s-exp multiline editing inserts a
syntax-aware newline: the bracket stack (strings/comments/char literals filtered
by the input scanner) drives indentation. s-exp follows the Racket rule from
edit-tui: a prefix that opens a bracket adds one 2-space level, otherwise stay
aligned 2 columns after the innermost open bracket (0 outside brackets). Shell
uses the same rules for `() [] {}` and falls back to the current line's leading
spaces/tabs for quote/line continuations. Alt+Enter inserts the same indented
newline directly. Tab in editing mode inserts two spaces.

Keymaps are layered like edit-tui scopes and can be bound per input mode:

```text
shell input : shell  -> editor -> global
s-exp input : sexp   -> editor -> global
```

More specific layers shadow less specific ones and unbound keys fall through.
`config/keymap.rkt` holds user bindings; `(binding key mods command)` and
string specs like `"C-t"`, `"M-b"`, `"C-M-x"`, `"S-left"` are supported, with
C-/M-/S- combinations normalized as chords. `editor-bind-key` accepts an
optional layer name (`'shell`, `'sexp`, `'editor`, `'global`).

Both input modes are syntax-colored through pure semantic role layers (scanner
-> role vectors -> theme faces -> styled lines -> ANSI at the sink):

- **括号匹配 / 括号着色**: strict bracket stack and pair map; 8-depth nested
  background palette, brighter bracket glyph, bold cursor + partner match.
  Strings, comments, character literals, and shell quotes hide their brackets.
- **字符着色**: lexical syntax roles for comments, strings/char literals,
  numbers, shell variables/operators; s-exp identifiers also get stable
  same-word coloring (djb2 hash, suppressed under the caret).
- **关键字着色**: Racket keywords by category (`def`/`control`/`macro`/
  `binding`/`module`); shell control words, definition keywords, and builtins.

Themes compose layers in a fixed order (bracket background -> word foreground
-> syntax foreground), so keyword/string color keeps bracket depth backgrounds.
Like edit-tui, scanners/theme are pure and return roles/faces only; ANSI bytes
are produced solely by `render/sink.rkt`.

## Shell syntax

Current shell mode supports: single/double quotes and backslash escapes,
`$VAR` / `${VAR}` / `$?` / `${work-path}`, positional parameters
`$0..$9` / `${10}` / `$#` / `$@` / `$*`, field splitting, `~` / `~/...`
home expansion, `* ? []` glob expansion, command substitution with `$[...]`
and backticks, leading/per-command environment assignments (`FOO=bar`,
`FOO=bar cmd`), pipeline negation `!` (including repeated `!!!`), groups
`{ ...; }`, subshells `[ ... ]` and `( ... )`, pipelines `|` and `|&`,
`&&` / `||` / `;` / newline sequencing, simple background `&`, redirections
`> >> < <>`, fd redirections `n>&m`, `>&`, `<&`, close `n>&-`,
incomplete-input continuation, builtins, and job control.

Shell control flow and functions:

- `if COND; then BODY; elif COND; then BODY; else BODY; fi`
- `for VAR in WORDS; do BODY; done` (or `for VAR; do BODY; done` over
  positional parameters)
- `while COND; do BODY; done` / `until COND; do BODY; done`
- `case WORD in PATTERN[|PATTERN]*) BODY ;; ... esac`
- `break [n]`, `continue [n]`, `return [code]`
- `NAME() { ...; }` / `function NAME { ...; }`, with function-scoped
  positional parameters; definitions persist across shell inputs
- `source FILE [args...]` / `.`, and `eval ...`

Additional builtins: `:`, `test` (string/integer/file/boolean expressions),
`set -- args...`, `shift [n]`, `source` / `.`, `eval`.

Parsing and expansion are functional:

- **Lexer**: a functional scan over the source string threading
  `(pos, cmd-pos?, group-depth, tokens)`. Whitespace is skipped; newline resets
  `cmd-pos?`; comments skip to newline; operators update `cmd-pos?`/depth
  (`{`/`[` are delimiters only in command position); words preserve command
  position for unquoted `!+` prefixes and command-introducing reserved words.
  Word scanners handle quotes, escapes, `$[...]`, backticks, and variables as
  pure recursive functions.
- **Parser**: pure recursive descent over an immutable token list. Every parse
  function takes the token list and returns `(values result remaining-tokens)`,
  with grammar levels `shell lines -> command-line -> and/or items -> pipeline
  -> command -> prefix/compound`. Unterminated constructs and trailing
  operators signal incomplete input rather than syntax errors.
- **Word expansion**: threads an immutable `exp-state` through word pieces for
  quote removal, substitutions, field splitting, and globbing.

Not yet implemented: heredocs/here-strings, arithmetic expansion and `(( ))`,
advanced parameter expansion (`${VAR:-default}`, `${#VAR}`, pattern removal),
arrays, aliases, traps, and `printf`/`read` builtins.

## Prompt / global state

Edit `config/prompt.rkt` to customize the prompt (loaded through
`config/main.rkt`). Prompt specs may be plain strings,
`styled-line` values, ANSI bytes or `tui/char` ops from racket-tui's `format-*`
helpers (`format-rgb-fg`, `format-rgb-fg-bg`, `format-256-fg`, `format-bold`,
...), or a thunk for dynamic prompts. `work-path` is the built-in global
working-directory variable:

```racket
(define shell-prompt
  (λ ()
    (bytes-append (format-rgb-fg 122 162 247 "magicsh")
                  (format-rgb-fg 110 118 129 (string-append ":" (work-path)))
                  " $ ")))
```

`work-path` is also available in the s-exp environment as a plain variable
(`work-path`, assignable with `set!`) and in shell syntax as `${work-path}`.
Global shell state lives in `magicsh/global-state.rkt`.

Built-in commands are implemented by `magicsh/shell/builtins/core.rkt`
(echo/pwd/cd/export/unset/exit/true/false/help/set/shift/source/eval),
`magicsh/shell/builtins/test.rkt` (`test` expression evaluator), and
`magicsh/shell/builtins/job-control.rkt` (jobs/fg/bg/wait/kill), exposed as
callable command values by `magicsh/shell/builtins/registry.rkt` (plus the
`ls` external-command wrapper). `config/builtins.rkt` composes/overrides the
command table with `command-lambda` / `make-external-command` / `commands+`;
its exported commands are visible as first-class command values in s-exp mode.

Command definitions come from:

- `make-command`: native handler `(args state io) -> (values state status)`
- `command-lambda`: simplified `(args in out [err]) -> status`
- `make-external-command`: explicit external program binding
- command values exported by configured s-exp dependency modules
- shell functions `name() { ...; }` stored in `shell-state-functions`
  (checked before the command registry)

The live session environment is a mutable `command-registry` shared by shell
mode and the s-exp evaluator (`current-shell-commands` /
`current-command-registry`):

```racket
(register-command!
  (command-lambda "echo"
    (λ (args in out) (out "custom\n") 0)))
(unregister-command! "echo")
(lookup-command "echo")
```

`register-command!` / `set-command!` replace by command name, and
`unregister-command!` removes it; subsequent shell commands and
`(sh-cmd "name" ...)` / `sh-run` resolve through the updated registry.
Direct namespace bindings like `(echo "hi")` remain ordinary Racket values
bound at evaluation time; use `(sh-cmd "echo" ...)` or `lookup-command` for
dynamic name resolution.

## s-exp command execution

The s-exp environment is the canonical execution layer. Shell syntax is
compiled into first-class shell computations over an explicit immutable
`sh-ctx` (`state`, `io`, `runtime`, `commands`):

```racket
;; computation = ctx -> (values ctx' status)
(sh-cmd "echo" "hi")
(sh-pipe (sh-cmd "echo" "hi") (sh-cmd "tr" "a-z" "A-Z"))
(sh-seq (sh-cmd "echo" "a") (sh-cmd "echo" "b"))
(sh-redirect (sh-cmd "echo" "x") 1 'out "out.txt")
(sh-subshell comp)
(sh-not comp)
```

Nothing executes eagerly; run explicitly with `sh-run` / `sh-run/i` /
`sh-run/string` / `sh-run/bytevector` / `sh-start`:

```racket
(sh-run (echo "hi"))
(sh-run/string (ls "-d" "/tmp"))
```

Control flow is Racket itself. `sh-bind` is only macro sugar over explicit
context threading and status passing:

```racket
(sh-bind (sh-cmd "test" "1" "=" "2")
  (λ (status)
    (if (zero? status)
        (sh-cmd "echo" "yes")
        (sh-cmd "echo" "no"))))
```

Shell syntax (`if`, `for`, `while`, `until`, `case`, functions, `&&`/`||`)
is parsed as surface syntax and transformed into the same computation layer.
Shell function frames use an explicit `argv` list passed to the function
computation; `$1`, `$@`, `$#`, `shift` correspond to `car`, the list itself,
`length`, and explicit new `argv` bindings.

`sh-run` returns an `sh-status` value (used to update `$?`; it is not printed
as REPL noise—use `println`/`format` to inspect it). A bare computation left
at the top level prints a hint instead of running.

## Run / test

```bash
make test
make test-unit
racket main.rkt
```
