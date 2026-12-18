#lang racket

;;; magicsh - exported callable builtin command values and builtin table

(require racket/list
         "../command.rkt"
         "core.rkt"
         "test.rkt"
         "job-control.rkt")

(provide
 echo pwd cd export unset exit true false colon
 sh-break sh-continue sh-return shift set-positional sh-test
 sh-source sh-dot sh-eval
 jobs fg bg wait kill help ls
 builtin-command-list builtin-commands builtin-names)

;; ── exported callable command values ──────────────────────────────────

(define echo (make-command "echo" builtin-echo "write arguments"))
(define pwd (make-command "pwd" builtin-pwd "print working directory"))
(define cd (make-command "cd" builtin-cd "change working directory"))
(define export (make-command "export" builtin-export "set environment variables"))
(define unset (make-command "unset" builtin-unset "remove environment variables"))
(define exit (make-command "exit" builtin-exit "exit the shell"))
(define true (make-command "true" builtin-true "return success"))
(define false (make-command "false" builtin-false "return failure"))
(define colon (make-command ":" builtin-colon "return success"))
(define sh-break (make-command "break" builtin-break "exit loop levels"))
(define sh-continue (make-command "continue" builtin-continue "continue loop levels"))
(define sh-return (make-command "return" builtin-return "return from function/source"))
(define shift (make-command "shift" builtin-shift "shift positional parameters"))
(define set-positional (make-command "set" builtin-set "set shell options/positional params"))
(define sh-test (make-command "test" builtin-test "evaluate conditional expression"))
(define sh-source (make-command "source" builtin-source "execute file in current shell"))
(define sh-dot (make-command "." builtin-source "execute file in current shell"))
(define sh-eval (make-command "eval" builtin-eval "evaluate shell source"))
(define jobs (make-command "jobs" builtin-jobs "list jobs"))
(define fg (make-command "fg" builtin-fg "resume job in foreground"))
(define bg (make-command "bg" builtin-bg "resume job in background"))
(define wait (make-command "wait" builtin-wait "wait for jobs"))
(define kill (make-command "kill" builtin-kill "send signal to process/job"))
(define help (make-command "help" builtin-help "list builtins"))
;; ls is an explicit external-command wrapper: callable/composable as (ls "-l")
;; while still spawning /bin/ls via PATH.
(define ls (make-external-command "ls" "ls"))

(define builtin-command-list
  (list echo pwd cd export unset exit true false colon
        sh-break sh-continue sh-return shift set-positional sh-test
        sh-source sh-dot sh-eval
        jobs fg bg wait kill help ls))

(define builtin-commands (make-command-table builtin-command-list))

(define (builtin-names)
  (command-table-names builtin-commands))
