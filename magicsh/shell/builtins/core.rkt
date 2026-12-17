#lang racket

;;; magicsh - core builtin handlers (echo/pwd/cd/export/unset/exit/true/false/help)

(require racket/list
         racket/string
         "../io.rkt"
         "../state.rkt"
         "../control.rkt")

(provide
 builtin-echo builtin-pwd builtin-cd builtin-export builtin-unset
 builtin-exit builtin-true builtin-false builtin-help)

(define (builtin-echo args st io)
  (define newline?
    (cond
      [(and (pair? args) (string=? (car args) "-n"))
       (set! args (cdr args)) #f]
      [else #t]))
  (io-write io (string-join args " "))
  (when newline? (io-write io "\n"))
  (values st 0))

(define (builtin-pwd args st io)
  (io-write io (string-append (shell-state-cwd st) "\n"))
  (values st 0))

(define (builtin-cd args st io)
  (define old (shell-state-cwd st))
  (define target
    (cond
      [(null? args)
       (or (shell-state-ref st "HOME")
           (begin (io-write-err io "cd: HOME not set\n") #f))]
      [(and (pair? args) (string=? (car args) "-"))
       (or (shell-state-ref st "OLDPWD")
           (begin (io-write-err io "cd: OLDPWD not set\n") #f))]
      [else (car args)]))
  (cond
    [(not target) (values st 1)]
    [else
     (define new-path
       (simplify-path (path->complete-path target old)))
     (if (directory-exists? new-path)
         (let* ([cwd (let ([s (path->string new-path)])
                       (if (and (> (string-length s) 1)
                                (char=? (string-ref s (sub1 (string-length s))) #\/))
                           (substring s 0 (sub1 (string-length s)))
                           s))]
                [st* (shell-state-set st "OLDPWD" old)])
           (define st** (shell-state-set st* "PWD" cwd))
           (values (shell-state (shell-state-env st**) cwd
                                (shell-state-status st**))
                   0))
         (begin
           (io-write-err io (format "cd: ~a: No such directory\n" target))
           (values st 1)))]))

(define (builtin-export args st io)
  (define ok? #t)
  (define st*
    (for/fold ([st st]) ([arg (in-list args)])
      (define m (regexp-match #px"^([A-Za-z_][A-Za-z0-9_]*)=(.*)$" arg))
      (cond
        [m (shell-state-set st (cadr m) (caddr m))]
        [(regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*$" arg)
         st]
        [else
         (io-write-err io (format "export: invalid name: ~a\n" arg))
         (set! ok? #f)
         st])))
  (values st* (if ok? 0 1)))

(define (builtin-unset args st io)
  (define st*
    (for/fold ([st st]) ([arg (in-list args)])
      (shell-state-unset st arg)))
  (values st* 0))

(define (builtin-exit args st io)
  (define code
    (cond
      [(null? args) (shell-state-status st)]
      [else
       (define n (string->number (car args)))
       (if (exact-integer? n) n
           (begin
             (io-write-err io "exit: numeric argument required\n")
             2))]))
  (raise (shell-exit (format "exit ~a" code)
                     (current-continuation-marks)
                     code)))

(define (builtin-true args st io) (values st 0))
(define (builtin-false args st io) (values st 1))

(define *help-text*
  (string-append
   "magicsh - Racket shell REPL\n"
   "\n"
   "Input modes:\n"
   "  Ctrl+T              toggle shell / s-exp mode (locks s-exp; only Ctrl+T exits)\n"
   "  first non-ws (        auto-enter unlocked s-exp mode (removing it reverts)\n"
   "  Enter               submit; in s-exp mode requires balanced form at end\n"
   "  Ctrl+C              cancel current input\n"
   "  shell mode          parse buffer as shell syntax (e.g. echo hi)\n"
   "  s-exp mode          evaluate Racket code; commands are lazy specs, run via sh-run\n"
   "                      e.g. (sh-run (sh-cmd \"ls\")) or (sh-run (echo \"hi\"))\n"
   "\n"
   "Built-in commands:\n"
   "  cd [dir]            change working directory\n"
   "  pwd                 print working directory\n"
   "  echo [-n] args...   write arguments\n"
   "  export NAME=VALUE   set environment variable\n"
   "  unset NAME...       remove environment variable\n"
   "  exit [code]         exit magicsh\n"
   "  true / false        return status 0 / 1\n"
   "  jobs                list jobs\n"
   "  fg [job]            resume job in foreground\n"
   "  bg [job]            resume job in background\n"
   "  wait [job...]       wait for jobs\n"
   "  kill [-SIG] target  send signal to pid or %job\n"
   "  ls [args...]        external ls wrapper (callable in s-exp mode)\n"
   "  help                show this help\n"
   "\n"
   "Built-in variables:\n"
   "  ${work-path}        current working directory in shell syntax\n"
   "  work-path           current working directory in s-exp mode (set! works)\n"
   "\n"
   "Configuration:\n"
   "  config/prompt.rkt   shell / s-exp prompt style\n"
   "  config/builtins.rkt built-in command table composition/overrides\n"
   "\n"
   "s-exp shell API: sh-run, sh-run/string, sh-start, sh-cmd, sh-pipe,\n"
   "  sh-redirect, sh-status, sh-jobs, sh-bg, sh-fg, sh-wait, sh-kill\n"))

(define (builtin-help args st io)
  (io-write io *help-text*)
  (values st 0))
