#lang racket

;;; rebuild/magicsh/exec/builtins.rkt
;;;
;;; Core builtin registry and handlers over the rebuild execution context.
;;; Protocol: (handler argv ctx) -> (values ctx' status)
;;; test/[ evaluator lives in builtin-test.rkt; job-control adapters live in
;;; builtin-jobs.rkt.  This module owns the protocol helpers and registry.
;;;
;;; argv excludes the command name.  Only configuration-affecting builtins
;;; replace config-env; cd only replaces runtime-env; source/eval/command
;;; substitution go through the explicit source-runner hook in sh-ctx.

(require racket/list
         racket/file
         racket/path
         racket/string
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/process-env.rkt"
         "../env/effective.rkt"
         "context.rkt"
         "io.rkt"
         "control.rkt"
         "builtin-test.rkt"
         "builtin-jobs.rkt")

(provide
 builtin-handler
 builtin-ids
 builtin-echo builtin-pwd builtin-cd builtin-export builtin-unset
 builtin-true builtin-false
 builtin-test builtin-bracket
 builtin-source builtin-eval builtin-set builtin-shift
 builtin-break builtin-continue builtin-return builtin-exit builtin-help
 builtin-jobs builtin-fg builtin-bg builtin-wait builtin-kill)

(define colon-id (string->symbol ":"))
(define bracket-id (string->symbol "["))
(define dot-id (string->symbol "."))

(define (write-out ctx v)
  (io-write (sh-ctx-io ctx) v))

(define (write-err ctx v)
  (io-write-err (sh-ctx-io ctx) v))

;; ── observation commands ──────────────────────────────────────────────

(define (builtin-echo argv ctx)
  (define-values (newline? args)
    (cond
      [(and (pair? argv) (string=? (car argv) "-n"))
       (values #f (cdr argv))]
      [else (values #t argv)]))
  (define text (string-append (string-join args " ")
                              (if newline? "\n" "")))
  (write-out ctx text)
  (values (sh-ctx-add-effect ctx 'io/write `(stdout ,text)) 0))

(define (builtin-pwd _argv ctx)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (define text (string-append cwd "\n"))
  (write-out ctx text)
  (values (sh-ctx-add-effect ctx 'io/write `(stdout ,text)) 0))

(define (builtin-true _argv ctx)
  (values ctx 0))

(define (builtin-false _argv ctx)
  (values ctx 1))

;; ── runtime-affecting command ─────────────────────────────────────────

(define (builtin-cd argv ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define old (runtime-env-cwd rt))
  (define env (effective-process-env cfg rt))
  (define target
    (cond
      [(null? argv) (hash-ref env "HOME" #f)]
      [(string=? (car argv) "-") (hash-ref env "OLDPWD" #f)]
      [else (car argv)]))
  (cond
    [(not target)
     (write-err ctx
                (if (null? argv)
                    "cd: HOME not set\n"
                    "cd: OLDPWD not set\n"))
     (values ctx 1)]
    [else
     (define target-path
       (simplify-path (path->complete-path target old)))
     (cond
       [(directory-exists? target-path)
        (define cwd (clean-path-string target-path))
        (define rt*
          (runtime-env-with-cwd
           (runtime-env-with-previous-cwd rt old)
           cwd))
        (define ctx* (sh-ctx-with-runtime ctx rt*))
        (values (sh-ctx-add-effect ctx* 'runtime/cwd cwd) 0)]
       [else
        (write-err ctx (format "cd: ~a: No such directory\n" target))
        (values ctx 1)])]))

;; ── configuration-affecting commands ───────────────────────────────────

(define name=value-rx #px"^([A-Za-z_][A-Za-z0-9_]*)=(.*)$")
(define name-only-rx #px"^[A-Za-z_][A-Za-z0-9_]*$")

(define (builtin-export argv ctx)
  (define-values (cfg ok?)
    (for/fold ([cfg (sh-ctx-config ctx)] [ok? #t])
              ([arg (in-list argv)])
      (define m (regexp-match name=value-rx arg))
      (cond
        [m
         (values (config-env-set-exported-var cfg (cadr m) (caddr m))
                 ok?)]
        [(regexp-match? name-only-rx arg)
         (values (config-env-set-exported cfg arg #t) ok?)]
        [else
         (write-err ctx (format "export: invalid name: ~a\n" arg))
         (values cfg #f)])))
  (define ctx* (sh-ctx-with-config ctx cfg))
  (define ctx-e (if (pair? argv)
                    (sh-ctx-add-effect ctx* 'config/export argv)
                    ctx*))
  (values ctx-e (if ok? 0 1)))

(define (builtin-unset argv ctx)
  (define cfg
    (for/fold ([cfg (sh-ctx-config ctx)]) ([arg (in-list argv)])
      (if (and (string? arg) (positive? (string-length arg)))
          (config-env-unset-var cfg arg)
          cfg)))
  (define ctx* (sh-ctx-with-config ctx cfg))
  (define ctx-e (if (pair? argv)
                    (sh-ctx-add-effect ctx* 'config/unset argv)
                    ctx*))
  (values ctx-e 0))

;; ── positional parameters ─────────────────────────────────────────────

(define (builtin-set argv ctx)
  (define rt (sh-ctx-runtime ctx))
  (cond
    [(null? argv)
     (define cfg (sh-ctx-config ctx))
     (for ([name (in-list (config-env-var-keys cfg))])
       (write-out ctx (format "~a=~a\n" name (config-env-var cfg name))))
     (values ctx 0)]
    [(string=? (car argv) "--")
     (values (sh-ctx-with-runtime ctx (runtime-env-with-args rt (cdr argv))) 0)]
    [else
     (write-err ctx (format "set: unsupported argument: ~a\n" (car argv)))
     (values ctx 1)]))

(define (builtin-shift argv ctx)
  (define n
    (cond
      [(null? argv) 1]
      [else
       (define v (string->number (car argv)))
       (and v (exact-integer? v) (>= v 0) v)]))
  (define rt (sh-ctx-runtime ctx))
  (define cur (runtime-env-args rt))
  (cond
    [(not n)
     (write-err ctx (format "shift: invalid count: ~a\n" (car argv)))
     (values ctx 1)]
    [(> n (length cur))
     (values ctx 1)]
    [else
     (values (sh-ctx-with-runtime ctx
                                  (runtime-env-with-args rt (list-tail cur n)))
             0)]))

;; ── control flow builtins ─────────────────────────────────────────────

(define (parse-positive-count arg cmd ctx)
  (cond
    [(not arg) 1]
    [else
     (define n (string->number arg))
     (if (and n (exact-integer? n) (> n 0))
         n
         (begin
           (write-err ctx (format "~a: invalid count: ~a\n" cmd arg))
           #f))]))

(define (builtin-break argv ctx)
  (define depth (current-loop-depth))
  (define n (parse-positive-count (and (pair? argv) (car argv)) "break" ctx))
  (cond
    [(not n) (values ctx 1)]
    [(<= depth 0)
     (write-err ctx "break: only meaningful in a for, while, or until loop\n")
     (values ctx 1)]
    [else (raise-break! (min n depth) ctx)]))

(define (builtin-continue argv ctx)
  (define depth (current-loop-depth))
  (define n (parse-positive-count (and (pair? argv) (car argv)) "continue" ctx))
  (cond
    [(not n) (values ctx 1)]
    [(<= depth 0)
     (write-err ctx "continue: only meaningful in a for, while, or until loop\n")
     (values ctx 1)]
    [else (raise-continue! (min n depth) ctx)]))

(define (builtin-return argv ctx)
  (define-values (code valid?)
    (cond
      [(null? argv)
       (values (runtime-env-status (sh-ctx-runtime ctx)) #t)]
      [else
       (define n (string->number (car argv)))
       (if (exact-integer? n) (values n #t) (values 2 #f))]))
  (cond
    [(<= (current-return-depth) 0)
     (write-err ctx "return: can only return from a function or sourced script\n")
     (values ctx 1)]
    [(not valid?)
     (write-err ctx "return: numeric argument required\n")
     (values ctx 2)]
    [else (raise-return! code ctx)]))

(define (builtin-exit argv ctx)
  (define code
    (cond
      [(null? argv) (runtime-env-status (sh-ctx-runtime ctx))]
      [else
       (define n (string->number (car argv)))
       (if (exact-integer? n)
           n
           (begin
             (write-err ctx "exit: numeric argument required\n")
             2))]))
  (raise (shell-exit (format "exit ~a" code)
                     (current-continuation-marks)
                     code
                     ctx)))

;; ── source / eval ─────────────────────────────────────────────────────

(define (builtin-source argv ctx)
  (cond
    [(null? argv)
     (write-err ctx "source: filename argument required\n")
     (values ctx 2)]
    [else
     (define file (car argv))
     (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
     (define src-path (path->complete-path file cwd))
     (cond
       [(directory-exists? src-path)
        (write-err ctx (format "source: ~a: Is a directory\n" file))
        (values ctx 1)]
       [(not (file-exists? src-path))
        (write-err ctx (format "source: ~a: No such file or directory\n" file))
        (values ctx 1)]
       [else
        (define source (file->string src-path))
        (define rt (sh-ctx-runtime ctx))
        (define caller-args (runtime-env-args rt))
        (define extra-args (cdr argv))
        (define use-temp-args? (pair? extra-args))
        (define start-ctx
          (if use-temp-args?
              (sh-ctx-with-runtime ctx (runtime-env-with-args rt extra-args))
              ctx))
        (define-values (ctx* status)
          (with-handlers
              ([shell-return?
                (λ (e) (values (shell-return-ctx e) (shell-return-code e)))])
            (parameterize ([current-return-depth (add1 (current-return-depth))])
              (sh-ctx-eval-source start-ctx source))))
        (define ctx-out
          (if use-temp-args?
              (sh-ctx-with-runtime
               ctx*
               (runtime-env-with-args (sh-ctx-runtime ctx*) caller-args))
              ctx*))
        (values ctx-out status)])]))

(define (builtin-eval argv ctx)
  (cond
    [(null? argv) (values ctx 0)]
    [else (sh-ctx-eval-source ctx (string-join argv " "))]))

;; ── help ──────────────────────────────────────────────────────────────

(define help-text
  (string-append
   "magicsh rebuild builtins: echo pwd cd export unset true false :\n"
   "  test [ expr | set -- args... shift [n] | source FILE [args] | eval ARGS...\n"
   "  break [n] continue [n] return [code] exit [code] help\n"))

(define (builtin-help _argv ctx)
  (write-out ctx help-text)
  (values ctx 0))

;; ── registry ──────────────────────────────────────────────────────────

(define builtin-handlers
  (make-immutable-hash
   (list (cons 'echo builtin-echo)
         (cons 'pwd builtin-pwd)
         (cons 'cd builtin-cd)
         (cons 'export builtin-export)
         (cons 'unset builtin-unset)
         (cons 'true builtin-true)
         (cons 'false builtin-false)
         (cons colon-id builtin-true)
         (cons 'test builtin-test)
         (cons bracket-id builtin-bracket)
         (cons 'source builtin-source)
         (cons dot-id builtin-source)
         (cons 'eval builtin-eval)
         (cons 'set builtin-set)
         (cons 'shift builtin-shift)
         (cons 'break builtin-break)
         (cons 'continue builtin-continue)
         (cons 'return builtin-return)
         (cons 'exit builtin-exit)
         (cons 'help builtin-help)
         (cons 'jobs builtin-jobs)
         (cons 'fg builtin-fg)
         (cons 'bg builtin-bg)
         (cons 'wait builtin-wait)
         (cons 'kill builtin-kill))))

(define builtin-ids (map car (hash->list builtin-handlers)))

(define (builtin-handler id)
  (hash-ref builtin-handlers id #f))
