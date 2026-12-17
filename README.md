# magicsh

Refactored Racket shell REPL with explicit functional/imperative boundaries and
all Linux FFI isolated under `magicsh/os/linux/`.

## Layout

```text
main.rkt                       # thin entry -> magicsh/app/boot.rkt

config/
  main.rkt                     # composable aggregate loaded by the runner
  prompt.rkt                   # styled shell/sexp prompt configuration
  builtins.rkt                 # builtin command table composition/overrides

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
    command.rkt keymap.rkt state.rkt
    edit.rkt motion.rkt commands.rkt dispatch.rkt
    sexp-scan.rkt

  ui/
    styled.rkt geometry.rkt viewport.rkt panel.rkt
    frame.rkt workspace.rkt op.rkt sexp-theme.rkt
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
    syntax/{ast,lexer,parser,expand}.rkt
    state.rkt env.rkt io.rkt command.rkt registry.rkt
    control.rkt signals.rkt foreground.rkt
    builtins/{core,job-control,registry}.rkt
    jobs/{table,select,reap,operations}.rkt
    exec/{expand,resolve,plan,builtin-stage,fd-bridge,pipeline,program,adapter}.rkt
    sexp/{status,spec,redirect,lower,run,job-api,deps,namespace,evaluator,api}.rkt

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
changes or input resets. s-exp mode enables bracket coloring, multi-line input,
and balanced-Enter gating; the prompt reflects the current mode and switching
preserves the draft.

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
(echo/pwd/cd/export/unset/exit/true/false/help) and
`magicsh/shell/builtins/job-control.rkt` (jobs/fg/bg/wait/kill), exposed as
callable command values by `magicsh/shell/builtins/registry.rkt` (plus the
`ls` external-command wrapper). `config/builtins.rkt` composes/overrides the
command table with `command-lambda` / `make-external-command` / `commands+`;
its exported commands are visible as lazy specs in s-exp mode.

## s-exp command execution

Commands and shell specs are lazy values; nothing is auto-executed just because
it is the top-level result. Execute explicitly with `sh-run` / `sh-run/i` /
`sh-run/string` / `sh-start`:

```racket
(sh-run (echo "hi"))
(sh-run (if 0 (echo "yes") (echo "no")))
(sh-run (sh-seq (echo "a") (echo "b")))
(sh-run/string (ls "-d" "/tmp"))
```

A bare command/spec left at the top level prints a hint instead of running.
`sh-run` returns an `sh-status` value (used to update `$?`; it is not printed as
REPL noise—use `println`/`format` to inspect it).

## Run / test

```bash
make test
make test-unit
racket main.rkt
```
