#lang racket

;;; magicsh/exec/builtins.rkt
;;;
;;; Core builtin registry and handlers over the execution context.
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
         "../env/fd.rkt"
         "../env/warnings.rkt"
         "../posix/options.rkt"
         "../syntax/word-expand.rkt"
         "context.rkt"
         "host.rkt"
         "io.rkt"
         "control.rkt"
         "../posix/common.rkt"
         "builtin-test.rkt"
         "builtin-jobs.rkt"
         "../posix/builtins.rkt"
         "../posix/printf.rkt"
         "../posix/options.rkt")

(provide
 builtin-handler
 builtin-ids
 builtin-echo builtin-pwd builtin-cd builtin-export builtin-unset
 builtin-true builtin-false
 builtin-test builtin-bracket
 builtin-source builtin-eval builtin-set builtin-shift
 builtin-break builtin-continue builtin-return builtin-exit builtin-help
 builtin-jobs builtin-fg builtin-bg builtin-wait builtin-kill
 builtin-exec builtin-command builtin-read builtin-getopts
 builtin-umask builtin-readonly builtin-times builtin-hash builtin-printf
 builtin-trap builtin-alias builtin-unalias builtin-type)

(define colon-id (string->symbol ":"))
(define bracket-id (string->symbol "["))
(define dot-id (string->symbol "."))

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

(define (print-exported-vars ctx cfg)
  (for ([name (in-list (config-env-exports cfg))])
    (define raw (config-env-var-entry cfg name))
    (write-out ctx
               (cond
                 [(and raw (not (config-tombstone? raw)))
                  (format "export ~a=~a\n" name raw)]
                 [else (format "export ~a\n" name)]))))

(define (builtin-export argv ctx)
  (cond
    [(null? argv)
     (print-exported-vars ctx (sh-ctx-config ctx))
     (values ctx 0)]
    [else
     (define-values (cfg ok?)
       (for/fold ([cfg (sh-ctx-config ctx)] [ok? #t])
                 ([arg (in-list argv)])
         (define m (regexp-match name=value-rx arg))
         (cond
           [m
            (define name (cadr m))
            (define old (config-env-var-entry cfg name))
            (with-handlers ([readonly-error?
                             (λ (e)
                               (write-err ctx (readonly-error-message e "export"))
                               (values cfg #f))])
              (define cfg*
                (config-env-set-exported-var cfg name (caddr m)))
              (when (shell-option-enabled? (sh-ctx-runtime ctx)
                                           'warn-overrides)
                (for ([line (in-list
                             (entry-override-warning-lines
                              'export 'vars name old
                              (config-env-var-entry cfg* name)))])
                  (write-err ctx line)))
              (values cfg* ok?))]
           [(regexp-match? name-only-rx arg)
            (values (config-env-set-exported cfg arg #t) ok?)]
           [else
            (write-err ctx (format "export: invalid name: ~a\n" arg))
            (values cfg #f)])))
     (define ctx* (sh-ctx-with-config ctx cfg))
     (define ctx-e (sh-ctx-add-effect ctx* 'config/export argv))
     (if ok?
         (values ctx-e 0)
         (special-fail ctx-e 2 1))]))

(define (builtin-unset argv ctx)
  (define-values (mode args)
    (let loop ([rest argv] [mode 'var] [seen? #f])
      (cond
        [(null? rest) (values mode '())]
        [(and (not seen?) (string=? (car rest) "--"))
         (loop (cdr rest) mode #t)]
        [(and (not seen?) (string=? (car rest) "-v"))
         (loop (cdr rest) 'var #t)]
        [(and (not seen?) (string=? (car rest) "-f"))
         (loop (cdr rest) 'func #t)]
        [(and (not seen?) (string-prefix? (car rest) "-"))
         (write-err ctx (format "unset: invalid option: ~a\n" (car rest)))
         (values 'error '())]
        [else (values mode rest)])))
  (cond
    [(eq? mode 'error) (special-fail ctx 2 2)]
    [else
     (define-values (cfg* ok?)
       (for/fold ([cfg (sh-ctx-config ctx)] [ok? #t])
                 ([arg (in-list args)])
         (cond
           [(not (regexp-match? name-only-rx arg))
            (write-err ctx (format "unset: invalid name: ~a\n" arg))
            (values cfg #f)]
           [(eq? mode 'func)
            (define key (string->symbol arg))
            (values (config-env-unbind-shell-command
                     (config-env-remove-def cfg key) arg)
                    ok?)]
           [else
            (with-handlers ([readonly-error?
                             (λ (e)
                               (write-err ctx (readonly-error-message e "unset"))
                               (values cfg #f))])
              (values (config-env-unset-var cfg arg) ok?))])))
     (define ctx* (sh-ctx-with-config ctx cfg*))
     (define ctx-e (if (pair? args)
                       (sh-ctx-add-effect ctx* 'config/unset args)
                       ctx*))
     (if ok?
         (values ctx-e 0)
         (special-fail ctx-e 2 1))]))

;; ── positional parameters ─────────────────────────────────────────────

(define (print-shell-options ctx rt)
  (for ([opt (in-list (shell-option-names))])
    (write-out ctx
               (format "~a ~a\n" opt
                       (if (shell-option-enabled? rt opt) "on" "off")))))

(define (builtin-set argv ctx)
  (define rt0 (sh-ctx-runtime ctx))
  (cond
    [(null? argv)
     (define cfg (sh-ctx-config ctx))
     (for ([name (in-list (config-env-var-keys cfg))])
       (write-out ctx (format "~a=~a\n" name (config-env-var cfg name))))
     (values ctx 0)]
    [else
     (let loop ([rest argv]
                [rt rt0]
                [rev-args '()]
                [args-mode? #f]
                [ok? #t])
       (cond
         [(null? rest)
          (define rt* (if args-mode?
                          (runtime-env-with-args rt (reverse rev-args))
                          rt))
          (define ctx* (sh-ctx-with-runtime ctx rt*))
          (if ok?
              (values ctx* 0)
              (special-fail ctx* 2 2))]
         [(and (not args-mode?) (string=? (car rest) "--"))
          (loop (cdr rest) rt '() #t ok?)]
         [(and (not args-mode?)
               (> (string-length (car rest)) 1)
               (memv (string-ref (car rest) 0) '(#\- #\+)))
          (define arg (car rest))
          (define enable? (char=? (string-ref arg 0) #\-))
          (cond
            [(or (string=? arg "-o") (string=? arg "+o"))
             (cond
               [(null? (cdr rest))
                (print-shell-options ctx rt)
                (loop '() rt rev-args args-mode? ok?)]
               [else
                (define opt-name (cadr rest))
                (define opt (shell-option-name-from-long opt-name))
                (cond
                  [opt
                   (loop (cddr rest)
                         (runtime-env-with-shell-option rt opt enable?)
                         rev-args args-mode? ok?)]
                  [else
                   (write-err ctx (format "set: unknown option: ~a\n" opt-name))
                   (loop (cddr rest) rt rev-args args-mode? #f)])])]
            [else
             (define chars (string->list (substring arg 1)))
             (define (apply-flags chars rt ok?)
               (cond
                 [(null? chars) (values rt ok?)]
                 [(char=? (car chars) #\o)
                  ;; Support combined `-o` followed by option name in the
                  ;; next loop iteration is not possible for attached form;
                  ;; accept `set -o pipefail` above and reject `-opipefail`.
                  (write-err ctx "set: option name required after -o\n")
                  (apply-flags (cdr chars) rt #f)]
                 [else
                  (define opt (shell-option-name-from-letter (car chars)))
                  (if opt
                      (apply-flags (cdr chars)
                                   (runtime-env-with-shell-option rt opt enable?)
                                   ok?)
                      (begin
                        (write-err ctx (format "set: invalid option: ~a\n"
                                               (car chars)))
                        (apply-flags (cdr chars) rt #f)))]))
             (define-values (rt* ok?*) (apply-flags chars rt ok?))
             (loop (cdr rest) rt* rev-args args-mode? ok?*)])]
         [else
          (loop (cdr rest) rt (cons (car rest) rev-args) #t ok?)]))]))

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
     (write-err ctx "shift: can't shift that many\n")
     (special-fail ctx 2 1)]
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
    [(not n) (special-fail ctx 2 1)]
    [(<= depth 0)
     (write-err ctx "break: only meaningful in a for, while, or until loop\n")
     (special-fail ctx 2 1)]
    [else (raise-break! (min n depth) ctx)]))

(define (builtin-continue argv ctx)
  (define depth (current-loop-depth))
  (define n (parse-positive-count (and (pair? argv) (car argv)) "continue" ctx))
  (cond
    [(not n) (special-fail ctx 2 1)]
    [(<= depth 0)
     (write-err ctx "continue: only meaningful in a for, while, or until loop\n")
     (special-fail ctx 2 1)]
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
     (special-fail ctx 2 1)]
    [(not valid?)
     (write-err ctx "return: numeric argument required\n")
     (special-fail ctx 2 2)]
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
  (define ctx* (run-exit-trap ctx code))
  (raise (shell-exit (format "exit ~a" code)
                     (current-continuation-marks)
                     code
                     ctx*)))

;; ── source / eval ─────────────────────────────────────────────────────

(define (builtin-source argv ctx)
  (cond
    [(null? argv)
     (write-err ctx "source: filename argument required\n")
     (special-fail ctx 2 2)]
    [else
     (define file (car argv))
     (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
     (define src-path (path->complete-path file cwd))
     (cond
       [(directory-exists? src-path)
        (write-err ctx (format "source: ~a: Is a directory\n" file))
        (special-fail ctx 2 1)]
       [(not (file-exists? src-path))
        (write-err ctx (format "source: ~a: No such file or directory\n" file))
        (special-fail ctx 2 1)]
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
                (λ (e) (values (shell-return-ctx e) (shell-return-code e)))]
               [(λ (e)
                  (and (exn:fail? e)
                       (not (shell-exit? e))
                       (not (shell-break? e))
                       (not (shell-continue? e))
                       (not (shell-expansion-error? e))))
                (λ (e)
                  (write-err ctx (format "source: ~a: ~a\n"
                                         file (exn-message e)))
                  (values ctx 2))])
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
    [else
     (with-handlers
         ([(λ (e)
             (and (exn:fail? e)
                  (not (shell-exit? e))
                  (not (shell-return? e))
                  (not (shell-break? e))
                  (not (shell-continue? e))
                  (not (shell-expansion-error? e))))
           (λ (e)
             (write-err ctx (format "eval: ~a\n" (exn-message e)))
             (special-fail ctx 2 2))])
       (sh-ctx-eval-source ctx (string-join argv " ")))]))

;; ── exec ──────────────────────────────────────────────────────────────

(define (builtin-exec argv ctx)
  (cond
    [(null? argv)
     ;; POSIX `exec` without a command persistently applies this command's
     ;; shell-level redirections (the stage-io fd table already reflects them).
     (define fds (io-fds (sh-ctx-io ctx)))
     (define rt* (runtime-env-with-fd-table (sh-ctx-runtime ctx) fds))
     (values (sh-ctx-with-runtime ctx rt*) 0)]
    [(> (current-subshell-depth) 0)
     ;; A simulated subshell is not a separate OS process; invoking execve
     ;; would replace the whole magicsh process.  Emulate replacement by
     ;; running the command in the subshell frame and terminating that frame
     ;; with the command's status.
     (define invoker (sh-ctx-invoker ctx))
     (cond
       [(not (procedure? invoker))
        (write-err ctx "exec: execution context has no command invoker\n")
        (special-fail ctx 126 126)]
       [else
        (define-values (ctx* status) (invoker ctx argv))
        (raise (shell-exit (format "exec ~a" (car argv))
                           (current-continuation-marks)
                           status
                           ctx*))])]
    [else
     (define host (sh-ctx-host ctx))
     (define exec-replace (host-exec-replace host))
     (cond
       [(not (procedure? exec-replace))
        (write-err ctx "exec: host does not support process replacement\n")
        (special-fail ctx 126 126)]
       [else
        (define cfg (sh-ctx-config ctx))
        (define rt (sh-ctx-runtime ctx))
        (define env (effective-process-env cfg rt))
        (define cwd (runtime-env-cwd rt))
        (define fds (io-fds (sh-ctx-io ctx)))
        (with-handlers
            ([exn:fail?
              (λ (e)
                (write-err ctx (format "exec: ~a\n" (exn-message e)))
                (define code
                  (if (regexp-match? #rx"not found" (exn-message e)) 127 126))
                (special-fail ctx code code))])
          (if (procedure-arity-includes? exec-replace 4)
              (exec-replace argv env cwd fds)
              (exec-replace argv env cwd))
          ;; exec-replace only returns if replacement failed silently.
          (values ctx 1))])]))

(define (builtin-command argv ctx)
  ((make-builtin-command builtin-handler) argv ctx))

;; ── help ──────────────────────────────────────────────────────────────

(define help-text
  (string-append
   "magicsh builtins: echo pwd cd export unset true false :\n"
   "  test [ expr | set -- args... shift [n] | source FILE [args] | eval ARGS...\n"
   "  break [n] continue [n] return [code] exit [code] exec CMD [ARG...]\n"
   "  command [-p|-v|-V] ... read [-r] [VAR...] getopts OPTSTRING VAR [ARG...]\n"
   "  umask [MODE] readonly [NAME[=VALUE]...] times hash [-r] [NAME...] printf FORMAT [ARG...]\n"
   "  trap [ACTION] COND... | trap -l | trap -p | alias [NAME[=VALUE]...] | unalias [-a] NAME...\n"
   "  type NAME...\n"
   "  help\n"))

(define (builtin-help _argv ctx)
  (write-out ctx help-text)
  (values ctx 0))

;; ── registry ──────────────────────────────────────────────────────────

(define builtin-handlers
  (make-immutable-hash
   (append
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
         (cons 'exec builtin-exec)
         (cons 'help builtin-help)
         (cons 'jobs builtin-jobs)
         (cons 'fg builtin-fg)
         (cons 'bg builtin-bg)
         (cons 'wait builtin-wait)
         (cons 'kill builtin-kill)
         (cons 'printf builtin-printf)
         (cons 'type builtin-type))
    (posix-builtin-entries (λ (id) (hash-ref builtin-handlers id #f))))))

(define builtin-ids (map car (hash->list builtin-handlers)))

(define (builtin-handler id)
  (hash-ref builtin-handlers id #f))
