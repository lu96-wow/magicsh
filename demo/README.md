# demo — programmatic input demos

`demo/` is intentionally outside `magicsh/`: the shell/UI core has no
dependency on anything here.  The demo runs the real TUI and real command
execution, but replaces only the keyboard input stream with a program.

- `script-input.rkt` — input builders that turn a demo script into blocking
  `tui` key/paste/resize events.
- `showcase-script.rkt` — readable step list: env inspection first, then
  building typed custom commands into config-env (sh-cmd and sh-parse +
  sh-quote), define-sh-lambda plain-Racket commands with lifted return values,
  shell/repl completion and docs, env-add/env-save/env-load/env-use switching,
  async notices.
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

(make-script-reader script)      ; () -> tui-event, usable as #:read-event
```

Defaults: `build-text`/`build-line` type at 35 ms per character;
`build-line` pauses 160 ms before pressing Enter.  Pass an explicit char delay
as the second argument to speed up or slow down typing:

```racket
(build-line "echo faster" 10)
```
