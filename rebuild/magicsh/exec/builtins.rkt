#lang racket

;;; rebuild/magicsh/exec/builtins.rkt
;;;
;;; Core builtin handlers over the rebuild execution context.
;;; Protocol: (handler argv ctx) -> (values ctx' status)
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
         "../os/signals.rkt"
         "host.rkt"
         "../os/process-ops.rkt"
         "../jobs/table.rkt"
         "../jobs/select.rkt"
         "../jobs/reap.rkt"
         "../jobs/operations.rkt"
         "../os/linux/signal.rkt")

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

(define (ordinary-exn? e)
  (and (exn? e)
       (not (shell-interrupted? e))
       (not (shell-signaled? e))))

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

;; ── test / [ ──────────────────────────────────────────────────────────

(define test-unary-ops
  '("-z" "-n" "-e" "-f" "-d" "-r" "-w" "-x" "-s" "-L" "-h"
    "-b" "-c" "-p" "-S" "-t"))

(define test-binary-ops
  '("=" "==" "!=" "<" ">" "-eq" "-ne" "-lt" "-le" "-gt" "-ge"
    "-ef" "-nt" "-ot"))

(define (test-eval argv cwd)
  (define (test-path p) (path->complete-path p cwd))
  (define (test-exists? p)
    (define path (test-path p))
    (or (file-exists? path) (directory-exists? path)))
  (define (test-permission? p perm)
    (with-handlers ([exn? (λ (e) #f)])
      (and (test-exists? p)
           (member perm (file-or-directory-permissions (test-path p)))
           #t)))
  (define (parse-integer s)
    (define v (string->number s))
    (if (exact-integer? v)
        v
        (error 'test "integer expression expected: ~a" s)))
  (define (eval-unary op arg)
    (cond
      [(string=? op "-z") (string=? arg "")]
      [(string=? op "-n") (not (string=? arg ""))]
      [(string=? op "-e") (test-exists? arg)]
      [(string=? op "-f") (file-exists? (test-path arg))]
      [(string=? op "-d") (directory-exists? (test-path arg))]
      [(or (string=? op "-L") (string=? op "-h"))
       (with-handlers ([exn? (λ (e) #f)])
         (link-exists? (test-path arg)))]
      [(string=? op "-s")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-size (test-path arg)) 0))]
      [(string=? op "-r") (test-permission? arg 'read)]
      [(string=? op "-w") (test-permission? arg 'write)]
      [(string=? op "-x") (test-permission? arg 'execute)]
      [(string=? op "-t") #f]
      [else #f]))
  (define (eval-binary a op b)
    (cond
      [(or (string=? op "=") (string=? op "==")) (string=? a b)]
      [(string=? op "!=") (not (string=? a b))]
      [(string=? op "<") (string<? a b)]
      [(string=? op ">") (string>? a b)]
      [(string=? op "-eq") (= (parse-integer a) (parse-integer b))]
      [(string=? op "-ne") (not (= (parse-integer a) (parse-integer b)))]
      [(string=? op "-lt") (< (parse-integer a) (parse-integer b))]
      [(string=? op "-le") (<= (parse-integer a) (parse-integer b))]
      [(string=? op "-gt") (> (parse-integer a) (parse-integer b))]
      [(string=? op "-ge") (>= (parse-integer a) (parse-integer b))]
      [(string=? op "-ef")
       (and (test-exists? a) (test-exists? b)
            (equal? (simplify-path (test-path a))
                    (simplify-path (test-path b))))]
      [(string=? op "-nt")
       (with-handlers ([exn? (λ (e) #f)])
         (> (file-or-directory-modify-seconds (test-path a))
            (file-or-directory-modify-seconds (test-path b))))]
      [(string=? op "-ot")
       (with-handlers ([exn? (λ (e) #f)])
         (< (file-or-directory-modify-seconds (test-path a))
            (file-or-directory-modify-seconds (test-path b))))]
      [else (error 'test "unknown binary operator: ~a" op)]))
  (define (parse-primary args)
    (cond
      [(null? args) (values #f '())]
      [(string=? (car args) "(")
       (define-values (v rest) (parse-or (cdr args)))
       (cond
         [(and (pair? rest) (string=? (car rest) ")"))
          (values v (cdr rest))]
         [else (error 'test "expected )")])]
      [else
       (define a (car args))
       (define rest (cdr args))
       (cond
         [(and (member a test-unary-ops) (pair? rest))
          (values (eval-unary a (car rest)) (cdr rest))]
         [(and (pair? rest)
               (member (car rest) test-binary-ops)
               (pair? (cdr rest)))
          (values (eval-binary a (car rest) (cadr rest)) (cddr rest))]
         [else (values (not (string=? a "")) rest)])]))
  (define (parse-not args)
    (cond
      [(and (pair? args) (string=? (car args) "!"))
       (define-values (v rest) (parse-not (cdr args)))
       (values (not v) rest)]
      [else (parse-primary args)]))
  (define (parse-and args)
    (define-values (v rest) (parse-not args))
    (let loop ([v v] [rest rest])
      (if (and (pair? rest) (string=? (car rest) "-a"))
          (let-values ([(rhs rest*) (parse-not (cdr rest))])
            (loop (and v rhs) rest*))
          (values v rest))))
  (define (parse-or args)
    (define-values (v rest) (parse-and args))
    (let loop ([v v] [rest rest])
      (if (and (pair? rest) (string=? (car rest) "-o"))
          (let-values ([(rhs rest*) (parse-and (cdr rest))])
            (loop (or v rhs) rest*))
          (values v rest))))
  (define-values (result rest) (parse-or argv))
  (unless (null? rest)
    (error 'test "too many arguments"))
  result)

(define (builtin-test argv ctx)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (with-handlers
      ([exn:fail? (λ (e)
                    (write-err ctx (format "~a\n" (exn-message e)))
                    (values ctx 2))])
    (define result (test-eval argv cwd))
    (values ctx (if result 0 1))))

(define (builtin-bracket argv ctx)
  (cond
    [(and (pair? argv) (string=? (last argv) "]"))
     (builtin-test (drop-right argv 1) ctx)]
    [else
     (write-err ctx "[: missing ]\n")
     (values ctx 2)]))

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

;; ── job control builtins ──────────────────────────────────────────────

(define (ctx-job-runtime ctx)
  (runtime-env-job-runtime (sh-ctx-runtime ctx)))

(define (ctx-process-ops ctx)
  (host-process-ops (sh-ctx-host ctx)))

(define (builtin-jobs _argv ctx)
  (define jr (ctx-job-runtime ctx))
  (when jr
    (reap-jobs! jr)
    (for ([line (in-list (runtime-job-lines jr))])
      (write-out ctx (string-append line "\n")))
    (runtime-prune-done! jr))
  (values ctx 0))

(define (builtin-fg argv ctx)
  (define jr (ctx-job-runtime ctx))
  (define ops (ctx-process-ops ctx))
  (cond
    [(not jr)
     (write-err ctx "fg: no such job\n")
     (values ctx 1)]
    [else
     (reap-jobs! jr)
     (define spec (and (pair? argv) (car argv)))
     (define job (runtime-select-job jr spec))
     (cond
       [(not job)
        (write-err ctx "fg: no such job\n")
        (values ctx 1)]
       [(eq? (job-state job) 'done)
        (write-err ctx (format "fg: job ~a has finished\n" (job-id job)))
        (runtime-prune-done! jr)
        (values ctx 1)]
       [else
        (write-out ctx (format "[~a] ~a\n" (job-id job) (job-command job)))
        (with-handlers ([ordinary-exn? (λ (e)
                                         (write-err ctx (format "fg: ~a\n" (exn-message e)))
                                         (values ctx 1))])
          (define-values (status _job) (runtime-fg! jr job ops))
          (values ctx status))])]))

(define (builtin-bg argv ctx)
  (define jr (ctx-job-runtime ctx))
  (define ops (ctx-process-ops ctx))
  (cond
    [(not jr)
     (write-err ctx "bg: no such job\n")
     (values ctx 1)]
    [else
     (reap-jobs! jr)
     (define spec (and (pair? argv) (car argv)))
     (define job (runtime-select-job jr spec))
     (cond
       [(not job)
        (write-err ctx "bg: no such job\n")
        (values ctx 1)]
       [(eq? (job-state job) 'done)
        (write-err ctx (format "bg: job ~a has finished\n" (job-id job)))
        (values ctx 1)]
       [else
        (with-handlers ([ordinary-exn? (λ (e)
                                         (write-err ctx (format "bg: ~a\n" (exn-message e)))
                                         (values ctx 1))])
          (define j* (runtime-bg! jr job ops))
          (write-out ctx (format "[~a] ~a &\n" (job-id j*) (job-command j*)))
          (values ctx 0))])]))

(define (builtin-wait argv ctx)
  (define jr (ctx-job-runtime ctx))
  (define ops (ctx-process-ops ctx))
  (cond
    [(not jr) (values ctx 0)]
    [else
     (reap-jobs! jr)
     (with-handlers ([ordinary-exn? (λ (e)
                                      (write-err ctx (format "wait: ~a\n" (exn-message e)))
                                      (values ctx 1))])
       (cond
         [(null? argv)
          (define status 0)
          (for ([j (in-list (runtime-jobs-list jr))]
                #:when (eq? (job-state j) 'running))
            (define-values (s _)
              (runtime-wait-job! jr (job-id j) ops))
            (set! status s))
          (values ctx status)]
         [else
          (define status 0)
          (for ([spec (in-list argv)])
            (define job (runtime-select-job jr spec))
            (cond
              [(not job)
               (write-err ctx (format "wait: no such job: ~a\n" spec))
               (set! status 127)]
              [else
               (define-values (s _)
                 (runtime-wait-job! jr (job-id job) ops))
               (set! status s)]))
          (values ctx status)]))]))

(define (builtin-kill argv ctx)
  (define jr (ctx-job-runtime ctx))
  (define ops (ctx-process-ops ctx))
  (define-values (sig targets)
    (cond
      [(and (pair? argv)
            (string-prefix? (car argv) "-")
            (> (string-length (car argv)) 1)
            (signal-number (substring (car argv) 1)))
       => (λ (n) (values n (cdr argv)))]
      [else (values SIGTERM argv)]))
  (cond
    [(null? targets)
     (write-err ctx "kill: usage: kill [-SIGNAL] pid|%job ...\n")
     (values ctx 1)]
    [(not (process-ops? ops))
     (write-err ctx "kill: current host has no OS process backend\n")
     (values ctx 1)]
    [else
     (define ok? #t)
     (for ([target (in-list targets)])
       (cond
         [(string-prefix? target "%")
          (define job (and jr (runtime-select-job jr target)))
          (if (not job)
              (begin
                (write-err ctx (format "kill: no such job: ~a\n" target))
                (set! ok? #f))
              (unless (runtime-signal-job! jr job sig ops)
                (write-err ctx (format "kill: failed for job ~a\n" target))
                (set! ok? #f)))]
         [else
          (define pid (string->number target))
          (cond
            [(not pid)
             (write-err ctx (format "kill: invalid target: ~a\n" target))
             (set! ok? #f)]
            [(not ((process-ops-send-signal! ops)
                   (inexact->exact pid) sig))
             (write-err ctx (format "kill: failed for pid ~a\n" target))
             (set! ok? #f)])]))
     (when jr (reap-jobs! jr))
     (values ctx (if ok? 0 1))]))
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
