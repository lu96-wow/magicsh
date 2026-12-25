#lang racket

;;; magicsh - headless walkthrough of the user-facing custom-command workflow
;;;
;;; Real interactive TUI: repl.rkt
;;; Scripted TUI tour:    demo/tui-demo.rkt
;;;
;;; This file tells the same story without the TUI:
;;; repeated long command -> typed custom command -> composed commands ->
;;; custom command docs/completion (in the TUI) -> saved and restored command
;;; pack.

(require "magicsh/session.rkt")

(define notes-file "/tmp/magicsh-demo.txt")
(define pack-file "/tmp/magicsh-demo-env")

(define (section title)
  (displayln (string-append "\n== " title " ==")))

(define (run-shell! sess source)
  (define-values (sess* status _fx)
    (session-run-source sess source))
  (printf "[exit ~a]\n" status)
  sess*)

(define (eval-repl! sess source)
  (define-values (sess* status _values _fx)
    (session-eval-repl sess source))
  (printf "[repl status ~a]\n" status)
  sess*)

(define (demo)
  (define sess0 (make-session))

  ;; 1. The pain: a repeated command with flags, a path and a pipeline.
  (section "1. A long command you would have to retype")
  (define sess1
    (run-shell!
     sess0
     (string-append
      "printf 'alpha\\nbeta one\\nBETA two\\ngamma\\nbeta three\\nbeta four\\n'"
      " > " notes-file)))
  (define sess2
    (run-shell! sess1 (format "grep -n -- 'beta' ~a" notes-file)))
  (define sess3
    (run-shell! sess2 (format "grep -n -i -- 'beta' ~a" notes-file)))

  ;; 2. One typed custom command that captures the useful arguments.
  (section "2. Define + bind a typed custom command")
  (define sess4
    (eval-repl!
     sess3
     (string-append
      "(define-sh (findnote\n"
      "  (pattern string #:positional? #t)\n"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\")\n"
      "  (ignore-case flag #:aliases '(\"-i\" \"--ignore-case\") #:default #f)\n"
      "  (limit integer #:aliases '(\"--limit\") #:default 3))\n"
      "  (sh-parse \"grep -n ~a -- ~a ~a | head -n ~a\"\n"
      "            (if ignore-case \"-i\" \"\")\n"
      "            (sh-quote pattern)\n"
      "            (sh-quote (path->string file))\n"
      "            limit))\n"
      "(bind-shell-command \"findnote\" findnote)")))

  ;; 3. The shell command is now short; defaults and options do the work.
  (section "3. Use the short command from shell mode")
  (define sess5 (run-shell! sess4 "findnote beta"))
  (define sess6 (run-shell! sess5 "findnote beta -i --limit 10"))

  ;; 4. Compose custom commands into bigger commands.
  (section "4. Compose custom commands into a report command")
  (define sess7
    (eval-repl!
     sess6
     (string-append
      "(define-sh-lambda (notestats\n"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\"))\n"
      "  (let loop ([in (open-input-file file)] [bytes 0] [lines 0])\n"
      "    (define b (read-byte in))\n"
      "    (if (eof-object? b)\n"
      "        (begin (close-input-port in)\n"
      "               (format \"bytes=~a lines=~a\\n\" bytes lines))\n"
      "        (loop in (add1 bytes) (if (= b 10) (add1 lines) lines)))))\n"
      "(bind-shell-command \"notestats\" notestats)\n"
      "(define-sh (notereport\n"
      "  (pattern string #:positional? #t)\n"
      "  (file path #:positional? #t #:default \"/tmp/magicsh-demo.txt\"))\n"
      "  (let ([f (path->string file)])\n"
      "    (sh-bind\n"
      "     (sh-cmd \"test\" \"-f\" f)\n"
      "     (λ (status)\n"
      "       (if (zero? status)\n"
      "           (sh-seq\n"
      "            (sh-cmd \"echo\" (string-append \"== \" f \" ==\"))\n"
      "            (sh-cmd \"notestats\" f)\n"
      "            (sh-cmd \"findnote\" pattern f))\n"
      "           (sh-parse \"echo ~a >&2; false\"\n"
      "                     (sh-quote (format \"missing: ~a\" file))))))))\n"
      "(bind-shell-command \"notereport\" notereport)")))
  (define sess8 (run-shell! sess7 "notestats"))
  (define sess9 (run-shell! sess8 "notereport beta"))

  ;; 5. Save/restore a command pack (config-env snapshot).
  (section "5. Save, mutate and restore the command pack")
  (define sess10
    (eval-repl!
     sess9
     (string-append
      "(define pack\n"
      "  (env-add (current-env)\n"
      "           (env-set-exported-var (env-empty) \"DEMO_TAG\" \"pack-v1\")))\n"
      "(save-env pack \"/tmp/magicsh-demo-env\")\n"
      "(env-use (env-set-exported-var pack \"DEMO_TAG\" \"edited-in-session\"))")))
  (define sess11
    (run-shell! sess10 "echo \"tag=$DEMO_TAG\"; notereport beta"))
  (define sess12
    (eval-repl! sess11
                "(env-use (load-env \"/tmp/magicsh-demo-env\"))"))
  (define sess13
    (run-shell! sess12
                "echo \"tag=$DEMO_TAG\"; findnote beta -i --limit 10"))

  ;; Cleanup temp files.
  (run-shell! sess13
              (format "rm -f ~a ~a" notes-file pack-file))
  (void))

(demo)
