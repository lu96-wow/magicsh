#lang racket

;;; demo/showcase-script.rkt - scripted tour of magicsh's core magic
;;;
;;; Story: env first, then building custom commands into env, then saving,
;;; loading and switching environments, plus shell/repl completion and docs.
;;; Pure data: a list of programmatic input steps produced by build-* helpers.

(require "script-input.rkt")

(provide showcase-script)

;; Press Enter after a human-length pause when typing multi-line Racket forms.
(define (build-enter)
  (build-script (build-wait 160) (build-key "enter")))

(define showcase-script
  (build-script
   ;; ═════════════════════════════════════════════════════════════════════
   ;; 1. ENV FIRST: config vars/expansions, runtime cwd, env inspection
   ;; ═════════════════════════════════════════════════════════════════════
   (build-wait 1000)

   (build-line "export MAGIC=42")
   (build-wait 750)
   (build-line "echo \"hello $MAGIC: $((6*7)) from $(printf magicsh)\"")
   (build-wait 1100)

   ;; runtime-env only: cd/pwd do not dirty config-env
   (build-line "cd /tmp")
   (build-wait 650)
   (build-line "pwd")
   (build-wait 850)

   ;; shell pipeline (still just shell surface syntax)
   (build-line "printf 'magicsh\\n' | tr a-z A-Z")
   (build-wait 1000)

   ;; Switch to repl and inspect config vars + runtime cwd together.
   (build-key "C-t")
   (build-wait 850)

   (build-line "(env-print")
   (build-line " #:sections '(vars runtime)")
   (build-line "#:max-entries 8")
   (build-text "#:color? #f)")
   (build-enter)
   (build-wait 1900)

   ;; Repl auto-completion is debounce-driven: pause mid-typing to open it.
   ;; Type "(env-", pause >600ms -> broad env-* menu; type "a", pause again ->
   ;; refined env-a/env-add menu; Down selects, Enter accepts.
   ;; C-c cancels the whole input (also clears the auto-paired ')').
   (build-text "(env-")
   (build-wait 1500)
   (build-text "a")
   (build-wait 1500)
   (build-key "down")
   (build-wait 750)
   (build-key "enter")
   (build-wait 650)
   (build-key "C-c")
   (build-wait 500)

   ;; Repl docs: C-x d looks up the project API name at the cursor; focus the
   ;; docs window with C-down and scroll it to show document reading.
   (build-text "env-add")
   (build-wait 450)
   (build-key "C-x")
   (build-wait 180)
   (build-key "d")
   (build-wait 1900)
   (build-key "C-down")
   (build-wait 900)
   (build-key "pagedown")
   (build-wait 1400)
   (build-key "C-g")
   (build-wait 650)
   (build-key "C-c")
   (build-wait 500)

   ;; ═════════════════════════════════════════════════════════════════════
   ;; 2. BUILD CUSTOM COMMAND INTO THE ENV (repl define-sh + shell binding)
   ;; ═════════════════════════════════════════════════════════════════════
   ;; Typed line by line; Enter at each source line; backspaces dedent body.
   (build-line "(define rep")
   (build-line "  (define-sh (rep")
   (build-line "            (n integer #:short \"-n\")")
   (build-line "(w string #:short \"-w\"))")
   (build-backspaces 10)
   (build-text "(sh-cmd \"echo\" (format \"~a x ~a\" n w))))")
   (build-enter)
   (build-wait 1100)

   (build-line "(bind-shell-command \"repeat\" rep)")
   (build-wait 750)

   ;; sh-parse bridges shell surface syntax into a first-class command.
   ;; sh-quote keeps the argument safe even when it contains shell operators.
   (build-line "(define pick")
   (build-line "  (define-sh (picker (pat string #:positional? #t))")
   (build-line "  (sh-parse")
   (build-line " \"for w in 'a||b' plain; do echo $w; done | grep -F -- ~a\"")
   (build-line "(sh-quote pat))))")
   (build-wait 1000)
   (build-line "(bind-shell-command \"pick\" picker)")
   (build-wait 850)

   ;; Show the env snapshot: vars + repl command definitions + shell bindings.
   (build-line "(env-print (current-env)")
   (build-line "           #:sections '(vars repl bind)")
   (build-text "#:color? #f)")
   (build-enter)
   (build-wait 1900)

   ;; Shell completion sees the custom binding from config-env: rep<Tab>.
   (build-key "C-t")
   (build-wait 850)
   (build-text "rep")
   (build-key "tab")
   (build-wait 1500)
   (build-key "down")
   (build-wait 750)
   (build-key "enter")
   (build-wait 550)
   (build-text " -w shell -n 3")
   (build-wait 300)
   (build-key "enter")
   (build-wait 1100)

   ;; ═════════════════════════════════════════════════════════════════════
   ;; 3. SAVE / LOAD / SWITCH ENVIRONMENTS (env snapshots include commands)
   ;; ═════════════════════════════════════════════════════════════════════
   (build-key "C-t")
   (build-wait 850)

   ;; Capture the current env (vars + repeat definition + binding).
   (build-line "(define env-a (current-env))")
   (build-wait 800)
   (build-line "(save-env env-a \"/tmp/magicsh-demo-env\")")
   (build-wait 900)

   ;; Build env-b functionally: add a second command + a new exported var,
   ;; then overlay it with env-a (right-biased env-add).
   (build-line "(define cmd-env")
   (build-line "  (env-bind-shell-command")
   (build-line " (env-define-sh (env-empty)")
   (build-line "               '(hi)")
   (build-line "'(sh-cmd \"echo\" \"hi from env-b\"))")
   (build-backspaces 15)
   (build-line "\"hi\" 'hi))")
   (build-wait 900)

   (build-line "(define env-b")
   (build-line "  (env-add")
   (build-line " (env-set-exported-var (env-empty) \"MAGIC_B\" \"99\")")
   (build-line "cmd-env")
   (build-line "env-a))")
   (build-wait 950)

   ;; Switch the whole session env to env-b.
   (build-line "(void (env-use env-b))")
   (build-wait 800)

   ;; Shell now sees env-b's vars and commands.
   (build-key "C-t")
   (build-wait 850)
   (build-line "echo \"A=$MAGIC B=$MAGIC_B\"")
   (build-wait 1150)
   (build-line "hi")
   (build-wait 1000)
   (build-line "repeat -w env-b -n 2")
   (build-wait 1150)

   ;; Back to repl: load the saved env file and switch the session to it.
   (build-key "C-t")
   (build-wait 850)
   (build-line "(void (env-use (load-env \"/tmp/magicsh-demo-env\")))")
   (build-wait 1000)

   ;; Shell is back on env-a: MAGIC_B gone, repeat command from snapshot.
   (build-key "C-t")
   (build-wait 850)
   (build-line "echo \"loaded A=$MAGIC B=$MAGIC_B\"")
   (build-wait 1150)
   (build-line "repeat -w saved -n 2")
   (build-wait 1150)
   ;; Restored sh-parse command: 'a||b' stays literal after sh-quote.
   (build-line "pick 'a||b'")
   (build-wait 1250)

   ;; ═════════════════════════════════════════════════════════════════════
   ;; 4. ASYNC NOTICES + CLEANUP + EXIT
   ;; ═════════════════════════════════════════════════════════════════════
   (build-line "sleep 1 &")
   (build-wait 2400)
   (build-key "C-down")
   (build-wait 800)
   (build-key "C-g")
   (build-wait 700)

   (build-line "rm -f /tmp/magicsh-demo-env")
   (build-wait 600)
   (build-line "echo \"magicsh env+command demo complete\"")
   (build-wait 1800)
   (build-line "exit")))
