# demo — programmatic input demos

`demo/` is intentionally outside `magicsh/`: the shell/UI core has no
dependency on anything here.  The demo runs the real TUI and real command
execution, but replaces only the keyboard input stream with a program.

- `script-input.rkt` — converts plain script steps into `tui` key/paste/resize
  events and returns a blocking `read-event` procedure.
- `tui-demo.rkt` — example scripted TUI session; ends with `exit`.

Run on a real terminal:

```bash
racket demo/tui-demo.rkt
# or
racket build.rkt run-tui-demo
```

The core seam is the optional `#:read-event` argument threaded through
`app/boot.rkt` → `app/repl-runner.rkt` → `app/tui-loop.rkt` into the existing
`make-input-pump`; the default remains `tui:read-event`.

Script steps:

```racket
(wait-ms 500)
(type-text "echo hi")
(press-key "enter")
(press-key "C-t")        ; any spec accepted by parse-key-spec
(paste-text "pwd")
(resize-window 24 80)
```
