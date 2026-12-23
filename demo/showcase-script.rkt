#lang racket

;;; demo/showcase-script.rkt - scripted tour of magicsh's core features
;;;
;;; Kept deliberately simple: env first, custom commands built into env with
;;; define-sh / define-sh-lambda, save/load/switch env, shell/repl completion
;;; and docs, then sh-parse in three small steps (placeholder, composition,
;;; positional parameter).

(require "script-input.rkt")

(provide showcase-script)

;; Press Enter after a short pause when typing multi-line Racket forms.
(define (build-enter)
  (build-script (build-wait 160) (build-key "enter")))

(define showcase-script
  (build-script
   ;; ── 1. env basics: config vars vs runtime cwd ────────────────────────
   (build-wait 1000)
   (build-line "export MAGIC=42")
   (build-wait 750)
   (build-line "echo \"MAGIC=$MAGIC arithmetic=$((6*7)) subst=$(printf ok)\"")
   (build-wait 1100)
   (build-line "cd /tmp")
   (build-wait 650)
   (build-line "pwd")
   (build-wait 850)

   ;; ── 2. repl: inspect env, completion pause, docs focus/scroll ────────
   (build-key "C-t")
   (build-wait 850)
   (build-line "(env-print #:sections '(vars runtime) #:color? #f)")
   (build-wait 1900)
   (build-line "(displayln \"note: config-env vars and runtime cwd are separate.\")")
   (build-wait 1200)

   ;; pause >600ms to trigger repl auto-completion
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

   ;; open docs, focus docs window, scroll, close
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

   ;; ── 3. sh-parse in three simple steps ────────────────────────────────
   ;; 1) simple ~a substitution -> lazy sh-comp -> sh-run
   (build-line "(define g (sh-parse \"echo hello ~a\" (sh-quote \"magic\")))")
   (build-wait 1000)
   (build-line "(sh-comp? g)")
   (build-wait 950)
   (build-line "(void (sh-run g))")
   (build-wait 1200)
   (build-line "(displayln \"note: sh-parse builds a lazy sh-comp; sh-run executes it.\")")
   (build-wait 1300)

   ;; 2) composition: printf | grep in one sh-comp
   (build-line "(define h")
   (build-line "  (sh-parse")
   (build-line " \"printf 'alpha\\\\nbeta\\\\n' | grep -F -- ~a\"")
   (build-line "(sh-quote \"beta\")))")
   (build-enter)
   (build-wait 1000)
   (build-line "(void (sh-run h))")
   (build-wait 1200)
   (build-line "(displayln \"note: printf | grep composes shell stages inside one sh-comp.\")")
   (build-wait 1300)

   ;; 3) pure AST parse check, then positional parameter via define-sh
   (build-line "(list? (sh-parse-ast \"echo hi\"))")
   (build-wait 900)
   (build-line "(define find-line")
   (build-line "  (define-sh (find-line (pat string #:positional? #t))")
   (build-line "    (sh-parse")
   (build-line "     \"printf 'alpha\\\\nbeta\\\\n' | grep -F -- ~a\"")
   (build-line "     (sh-quote pat))))")
   (build-enter)
   (build-wait 1000)
   (build-line "(bind-shell-command \"search\" find-line)")
   (build-wait 850)
   (build-line "(displayln \"note: #:positional? #t binds the first argv token to pat.\")")
   (build-wait 1300)

   ;; ── 4. define-sh-lambda: plain Racket body, lifted return value ──────
   ;; A string return becomes stdout; an integer return becomes exit status.
   (build-line "(define-sh-lambda (up (who string #:positional? #t))")
   (build-line "  (string-append (string-upcase who) \"\\n\"))")
   (build-enter)
   (build-wait 950)
   (build-line "(bind-shell-command \"shout\" up)")
   (build-wait 850)
   (build-line "(define-sh-lambda (check-status (n integer #:positional? #t))")
   (build-line "  (if (> n 0) 0 3))")
   (build-enter)
   (build-wait 950)
   (build-line "(bind-shell-command \"check\" check-status)")
   (build-wait 850)
   (build-line "(displayln \"note: define-sh-lambda lifts string to stdout and integer to status.\")")
   (build-wait 1300)

   ;; ── 5. show env + shell completion for the custom command ────────────
   (build-line "(env-print (current-env) #:sections '(vars repl bind) #:color? #f)")
   (build-wait 1900)

   (build-key "C-t")
   (build-wait 850)
   (build-text "sea")
   (build-key "tab")
   (build-wait 1400)
   (build-key "down")
   (build-wait 700)
   (build-key "enter")
   (build-wait 500)
   (build-text " beta")
   (build-wait 300)
   (build-key "enter")
   (build-wait 1100)
   (build-line "shout magic")
   (build-wait 1100)
   (build-line "check 0")
   (build-wait 1100)

   ;; ── 6. save / switch / load env (snapshots include commands) ─────────
   (build-key "C-t")
   (build-wait 850)
   (build-line "(define env-a (current-env))")
   (build-wait 800)
   (build-line "(save-env env-a \"/tmp/magicsh-demo-env\")")
   (build-wait 900)
   (build-line "(define env-b")
   (build-line "  (env-add")
   (build-line "   (env-set-exported-var (env-empty) \"MAGIC_B\" \"99\")")
   (build-line "   env-a))")
   (build-wait 950)
   (build-line "(void (env-use env-b))")
   (build-wait 850)

   (build-key "C-t")
   (build-wait 850)
   (build-line "echo \"env-b: A=$MAGIC B=$MAGIC_B\"")
   (build-wait 1100)
   (build-line "search beta")
   (build-wait 1000)

   (build-key "C-t")
   (build-wait 850)
   (build-line "(void (env-use (load-env \"/tmp/magicsh-demo-env\")))")
   (build-wait 1000)

   (build-key "C-t")
   (build-wait 850)
   (build-line "echo \"env-a restored: A=$MAGIC B=$MAGIC_B\"")
   (build-wait 1100)
   (build-line "search beta")
   (build-wait 1000)

   ;; ── 7. async notice + cleanup + exit ─────────────────────────────────
   (build-line "sleep 1 &")
   (build-wait 2300)
   (build-key "C-down")
   (build-wait 750)
   (build-key "C-g")
   (build-wait 650)
   (build-line "rm -f /tmp/magicsh-demo-env")
   (build-wait 700)
   (build-line "exit")))
