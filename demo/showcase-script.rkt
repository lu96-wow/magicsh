#lang racket

;;; demo/showcase-script.rkt - user-facing scripted tour of magicsh
;;;
;;; Story: start from a long, option-heavy command that users repeat and
;;; mistype; turn it into a typed custom command with defaults; compose that
;;; command into bigger reusable commands; discover it through completion and
;;; generated docs; then save/restore the whole command pack as an env snapshot.
;;;
;;; The tour intentionally avoids internal config/runtime algebra until the
;;; final persistence step, and never teaches sh-parse as an isolated topic:
;;; sh-parse/sh-quote appear only where a command needs real shell syntax.

(require "script-input.rkt")

(provide showcase-script)

;; Typing cadence: shell commands are readable at human speed; longer Racket
;; forms use a faster cadence so the demo stays brisk.
(define shell-delay 18)
(define code-delay 8)

(define (shell-line text)
  (build-line text shell-delay))

;; Type one complete Racket line and submit it.
(define (code-line text)
  (build-line text code-delay))

;; Type a multi-line Racket form (editor handles line-break indentation) and
;; keep a short pause after submission so its result is visible in the TUI.
(define (code-form code)
  (build-script
   (build-code-form code code-delay)
   (build-wait 700)))

(define showcase-script
  (build-script
   ;; ── 1. The pain: a repeated command with flags, a path and a pipeline ──
   (build-wait 800)
   (shell-line
    "printf 'alpha\\nbeta one\\nBETA two\\ngamma\\nbeta three\\nbeta four\\n' > /tmp/magicsh-demo.txt")
   (build-wait 500)
   (shell-line "grep -n -- 'beta' /tmp/magicsh-demo.txt")
   (build-wait 800)
   (shell-line "grep -n -i -- 'beta' /tmp/magicsh-demo.txt")
   (build-wait 900)

   ;; ── 2. Define a typed, defaulted custom command in REPL ────────────────
   ;; First custom command stays short: typed params/defaults + one sh-parse
   ;; pipeline + sh-quote for safe pattern/file insertion.
   (build-key "C-t")
   (build-wait 650)
   (code-form
    '("(define-sh (findnote"
      "  (pattern string #:positional? #t)"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\")"
      "  (ignore-case flag #:aliases '(\"-i\" \"--ignore-case\") #:default #f)"
      "  (limit integer #:aliases '(\"--limit\") #:default 3))"
      "  (sh-parse \"grep -n ~a -- ~a ~a | head -n ~a\""
      "            (if ignore-case \"-i\" \"\")"
      "            (sh-quote pattern)"
      "            (sh-quote (path->string file))"
      "            limit))"))
   (code-line "(bind-shell-command \"findnote\" findnote)")
   (build-wait 650)

   ;; ── 3. Use the custom command from shell; completion finds it ──────────
   (build-key "C-t")
   (build-wait 650)
   (build-text "find")
   (build-key "tab")
   (build-wait 1200)
   (build-key "down")
   (build-wait 450)
   (build-key "enter")
   (build-wait 250)
   (build-text " beta")
   (build-wait 200)
   (build-key "enter")
   (build-wait 1000)
   (shell-line "findnote beta -i --limit 10")
   (build-wait 1000)

   ;; ── 4. Custom command docs come from its definition source ─────────────
   (build-text "findnote")
   (build-wait 200)
   (build-key "C-x")
   (build-wait 120)
   (build-key "d")
   (build-wait 1400)
   (build-key "C-down")
   (build-wait 500)
   (build-key "pagedown")
   (build-wait 900)
   (build-key "C-g")
   (build-wait 450)
   (build-key "C-c")
   (build-wait 450)

   ;; ── 5. Compose custom commands into bigger commands ────────────────────
   ;; notestats is a plain Racket command body (define-sh-lambda).
   ;; notereport reuses both custom commands via sh-seq + sh-cmd and uses
   ;; sh-bind for a runtime file-exists check.
   (build-key "C-t")
   (build-wait 650)
   (code-form
    '("(define-sh-lambda (notestats"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\"))"
      "  (let loop ([in (open-input-file file)] [bytes 0] [lines 0])"
      "    (define b (read-byte in))"
      "    (if (eof-object? b)"
      "        (begin (close-input-port in)"
      "               (format \"bytes=~a lines=~a\\n\" bytes lines))"
      "        (loop in (add1 bytes) (if (= b 10) (add1 lines) lines)))))"))
   (code-line "(bind-shell-command \"notestats\" notestats)")
   (code-form
    '("(define-sh (notereport"
      "  (pattern string #:positional? #t)"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\"))"
      "  (let ([f (path->string file)])"
      "    (sh-bind"
      "     (sh-cmd \"test\" \"-f\" f)"
      "     (λ (status)"
      "       (if (zero? status)"
      "           (sh-seq"
      "            (sh-cmd \"echo\" (string-append \"== \" f \" ==\"))"
      "            (sh-cmd \"notestats\" f)"
      "            (sh-cmd \"findnote\" pattern f))"
      "           (sh-parse \"echo ~a >&2; false\""
      "                     (sh-quote (format \"missing: ~a\" file))))))))"))
   (code-line "(bind-shell-command \"notereport\" notereport)")
   (build-wait 600)

   ;; ── 6. Run the composed commands from shell ────────────────────────────
   (build-key "C-t")
   (build-wait 650)
   (shell-line "notestats")
   (build-wait 800)
   (shell-line "notereport beta")
   (build-wait 1100)

   ;; ── 7. Save the custom command pack, mutate, then restore it ───────────
   (build-key "C-t")
   (build-wait 650)
   (code-form
    '("(define pack"
      "  (env-add (current-env)"
      "           (env-set-exported-var (env-empty) \"DEMO_TAG\" \"pack-v1\")))"))
   (code-line "(save-env pack \"/tmp/magicsh-demo-env\")")
   (code-line
    "(env-use (env-set-exported-var pack \"DEMO_TAG\" \"edited-in-session\"))")
   (build-wait 600)

   (build-key "C-t")
   (build-wait 650)
   (shell-line "echo \"tag=$DEMO_TAG\"; notereport beta")
   (build-wait 1100)

   ;; Reload the saved pack: exported settings and custom commands return.
   (build-key "C-t")
   (build-wait 650)
   (code-line "(env-use (load-env \"/tmp/magicsh-demo-env\"))")
   (build-wait 650)

   (build-key "C-t")
   (build-wait 650)
   (shell-line "echo \"tag=$DEMO_TAG\"; findnote beta -i --limit 10")
   (build-wait 1100)

   ;; ── 8. Clean up temp files and exit ────────────────────────────────────
   (shell-line "rm -f /tmp/magicsh-demo.txt /tmp/magicsh-demo-env")
   (build-wait 500)
   (shell-line "exit")))
