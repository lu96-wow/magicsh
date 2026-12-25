# demo — scripted tour of the user-facing workflow

`demo/` is intentionally outside `magicsh/`: the shell/UI core has no
dependency on anything here.  The demo runs the real TUI and real command
execution, but replaces only the keyboard input stream with a program.

For the full guided explanation of the concepts behind this demo, read the
[User Tutorial](../docs/tutorial.md).

For the same story without the TUI, run the headless walkthrough:

```bash
racket demo.rkt
# or
racket build.rkt run
```

The tour is built around the project's main goal: **stop retyping long,
option-heavy commands and their arguments**.  It shows how a painful repeated
command becomes a reusable typed command, then a building block for bigger
commands, then a discoverable, snapshot-able command pack.

## The tour

1. **The pain** — create a small notes file and repeatedly type a long
   `grep -n -i -- PATTERN FILE` command.
2. **A small typed custom command** — define `findnote` with `define-sh`:
   - required positional `pattern` and optional positional `file` with default;
   - boolean flag `-i` and integer option `--limit` with default;
   - one `sh-parse` pipeline + `sh-quote` for the actual grep/head syntax;
   - `bind-shell-command` exposes it in shell mode.
   The first custom command is kept short and focused: one clear definition,
   then immediately usable from the shell.
3. **Use it from the shell** — `findnote beta`, then
   `findnote beta -i --limit 10`; shell completion lists the custom command.
4. **Generated docs** — `C-x d` on `findnote` shows docs generated from the
   stored command definition, so custom commands are discoverable like
   builtins.
5. **Compose commands** — `notestats` uses `define-sh-lambda` for a plain
   Racket body; `notereport` uses `sh-bind` + `sh-seq` + `sh-cmd` to check the
   file at runtime and reuse `notestats` and `findnote`.
6. **Command packs** — build an env value with `env-add`/`env-set-exported-var`,
   `save-env` it to a file, mutate the session, then `load-env` + `env-use`
   to restore the exported settings and custom commands.

Key user concepts shown in order:

- definitions (`define-sh` / `define-sh-lambda`) are separate from shell names
  (`bind-shell-command`);
- command arguments are typed, defaulted and parsed before the command body;
- a command is a lazy `sh-comp` composed from `sh-cmd` / `sh-seq` / `sh-bind` /
  `sh-parse`;
- custom commands appear in completion and docs;
- `config-env` snapshots include command definitions and bindings, not cwd or
  Racket namespace state.

## Files

- `script-input.rkt` — input builders that turn a demo script into blocking
  `tui` key/paste/resize events.
- `showcase-script.rkt` — the ordered tour above.
- `tui-demo.rkt` — runs the real TUI with `showcase-script`; ends with `exit`.
- `debug-replay.rkt` — headless debug replay; prints buffer/mode/cursor/
  completion/docs/notices state after every script step (and optionally every
  typed character or the rendered screen).

Run on a real terminal:

```bash
racket demo/tui-demo.rkt
# or
racket build.rkt run-tui-demo
```

Debug the script headlessly (no TTY needed):

```bash
racket demo/debug-replay.rkt
racket demo/debug-replay.rkt --screen
racket demo/debug-replay.rkt --events
racket demo/debug-replay.rkt --from 40 --to 70
# or
racket build.rkt debug-tui-demo
```

The core seam is the optional `#:read-event` argument threaded through
`app/boot.rkt` → `app/repl-runner.rkt` → `app/tui-loop.rkt` into the existing
`make-input-pump`; the default remains `tui:read-event`.

## Input builders

Build one flat script with `build-script`; helpers may be nested:

```racket
(define script
  (build-script
   (build-wait 500)
   (build-line "echo hi")         ; type + short pause + Enter
   (build-key "C-t")              ; any spec accepted by parse-key-spec
   (build-keys "C-x" "d")         ; several keys in order
   (build-backspaces 10)          ; human-like dedent / editing
   (build-key "C-c")              ; cancel/reset whole input (clears auto-pairs)
   (build-text "ec")              ; type characters with cadence
   (build-paste "pwd")            ; bracketed-paste input event
   (build-resize 24 80)))         ; programmatic window resize

;; Multi-line Racket form: keep normal source indentation, but let the editor
;; insert line-break indentation.  build-code-form presses Enter between lines
;; and only emits the indentation delta before each continuation line.
(build-code-form
 '("(define-sh (greet who)"
   "  (sh-cmd \"echo\" who))")
 8)

(make-script-reader script)      ; () -> tui-event, usable as #:read-event
```

Defaults: `build-text`/`build-line` type at 35 ms per character;
`build-line` pauses 160 ms before pressing Enter.  Pass an explicit char delay
as the second argument to speed up or slow down typing:

```racket
(build-line "echo faster" 10)
```
