#lang racket

;;; magicsh - core builtin handlers (echo/pwd/cd/export/unset/exit/true/false/help)

(require racket/list
         racket/string
         racket/file
         racket/path
         "../io.rkt"
         "../state.rkt"
         "../control.rkt")

(provide
 builtin-echo builtin-pwd builtin-cd builtin-export builtin-unset
 builtin-exit builtin-true builtin-false builtin-help
 builtin-colon builtin-break builtin-continue builtin-return
 builtin-shift builtin-set
 builtin-source builtin-eval)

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
           (values (shell-state-with-cwd st** cwd) 0))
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

(define (builtin-source args st io)
  (cond
    [(null? args)
     (io-write-err io "source: filename argument required\n")
     (values st 2)]
    [else
     (define file (car args))
     (define path (path->complete-path file (shell-state-cwd st)))
     (cond
       [(or (file-exists? path) (directory-exists? path))
        (cond
          [(directory-exists? path)
           (io-write-err io (format "source: ~a: Is a directory\n" file))
           (values st 1)]
          [else
           (define executor (current-source-executor))
           (unless executor
             (error 'magicsh "source is not available here"))
           (define caller-args (shell-state-args st))
           (define extra-args (cdr args))
           (define use-temp-args? (pair? extra-args))
           (define st-in (if use-temp-args?
                             (shell-state-with-args st extra-args)
                             st))
           (define source
             (with-handlers
                 ([exn? (λ (e)
                          (io-write-err io
                                        (format "source: ~a: ~a\n"
                                                file (exn-message e)))
                          #f)])
               (file->string path)))
           (cond
             [(not source) (values st 1)]
             [else
              (define-values (st* status)
                (parameterize ([current-return-depth
                                (add1 (current-return-depth))])
                  (with-handlers
                      ([shell-return?
                        (λ (e)
                          (values (shell-return-state e)
                                  (shell-return-code e)))])
                    (executor source st-in io))))
              (define st-out
                (if use-temp-args?
                    (shell-state-with-args st* caller-args)
                    st*))
              (values st-out status)])])]
       [else
        (io-write-err io (format "source: ~a: No such file or directory\n" file))
        (values st 1)])]))

(define (builtin-eval args st io)
  (if (null? args)
      (values st 0)
      (let ([executor (current-source-executor)])
        (unless executor
          (error 'magicsh "eval is not available here"))
        (executor (string-join args " ") st io))))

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
(define (builtin-colon args st io) (values st 0))

(define (parse-positive-count arg cmd io)
  (cond
    [(not arg) 1]
    [else
     (define n (string->number arg))
     (if (and n (exact-integer? n) (> n 0))
         n
         (begin
           (io-write-err io (format "~a: invalid count: ~a\n" cmd arg))
           #f))]))

(define (builtin-break args st io)
  (define depth (current-loop-depth))
  (define n (parse-positive-count (and (pair? args) (car args)) "break" io))
  (cond
    [(not n) (values st 1)]
    [(<= depth 0)
     (io-write-err io "break: only meaningful in a for, while, or until loop\n")
     (values st 1)]
    [else
     (raise-break! (min n depth) st)]))

(define (builtin-continue args st io)
  (define depth (current-loop-depth))
  (define n (parse-positive-count (and (pair? args) (car args)) "continue" io))
  (cond
    [(not n) (values st 1)]
    [(<= depth 0)
     (io-write-err io "continue: only meaningful in a for, while, or until loop\n")
     (values st 1)]
    [else
     (raise-continue! (min n depth) st)]))

(define (builtin-return args st io)
  (define-values (code valid?)
    (cond
      [(null? args) (values (shell-state-status st) #t)]
      [else
       (define n (string->number (car args)))
       (if (exact-integer? n) (values n #t) (values 2 #f))]))
  (cond
    [(<= (current-return-depth) 0)
     (io-write-err io "return: can only return from a function or sourced script\n")
     (values st 1)]
    [(not valid?)
     (io-write-err io "return: numeric argument required\n")
     (values st 2)]
    [else (raise-return! code st)]))

(define (builtin-shift args st io)
  (define n
    (cond
      [(null? args) 1]
      [else
       (define v (string->number (car args)))
       (and v (exact-integer? v) (>= v 0) v)]))
  (define cur (shell-state-args st))
  (cond
    [(not n)
     (io-write-err io (format "shift: invalid count: ~a\n" (car args)))
     (values st 1)]
    [(> n (length cur))
     (values st 1)]
    [else
     (values (shell-state-with-args st (drop cur n)) 0)]))

(define (builtin-set args st io)
  (cond
    [(null? args)
     (for ([name (in-list (sort (hash-keys (shell-state-env st)) string<?))])
       (io-write io (format "~a=~a\n" name
                            (hash-ref (shell-state-env st) name))))
     (values st 0)]
    [(string=? (car args) "--")
     (values (shell-state-with-args st (cdr args)) 0)]
    [else
     (io-write-err io (format "set: unsupported argument: ~a\n" (car args)))
     (values st 1)]))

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
   "  true / false / :    return status 0 / 1 / 0\n"
   "  test EXPR           evaluate conditional expression\n"
   "  set -- args...      set positional parameters\n"
   "  shift [n]           shift positional parameters\n"
   "  break [n]           exit n loop levels\n"
   "  continue [n]        continue n loop levels\n"
   "  return [code]       return from function/sourced script\n"
   "  source FILE [args]  execute FILE in current shell state\n"
   "  eval ARGS...        evaluate joined arguments as shell source\n"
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
   "  $0..$9 $# $@ $*     positional parameters and argument count\n"
   "  work-path           current working directory in s-exp mode (set! works)\n"
   "\n"
   "Configuration:\n"
   "  config/prompt.rkt   shell / s-exp prompt style\n"
   "  config/builtins.rkt built-in command table composition/overrides\n"
   "\n"
   "s-exp shell API: sh-run, sh-run/string, sh-start, sh-cmd, sh-pipe,\n"
   "  sh-redirect, sh-bind, sh-subshell, sh-not, sh-status,\n"
   "  sh-jobs, sh-bg, sh-fg, sh-wait, sh-kill\n"
   "  register-command!, set-command!, unregister-command!, lookup-command\n"
   "  make-command, command-lambda, make-external-command\n"))

(define (builtin-help args st io)
  (io-write io *help-text*)
  (values st 0))
