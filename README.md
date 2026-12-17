# magicsh

Refactored Racket shell REPL with explicit functional/imperative boundaries and
all Linux FFI isolated under `magicsh/os/linux/`.

## Layout

```text
main.rkt                       # thin entry -> magicsh/app/boot.rkt

magicsh/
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

demo/
  repl-demo.rkt
  handoff-driver.rkt

tests/
  unit/test-*.rkt
  pty/pty-*.py
  support/pty_harness.py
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

## Run / test

```bash
make test
make test-unit
make test-pty
racket main.rkt
racket demo/repl-demo.rkt
```
