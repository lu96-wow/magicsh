#lang racket

;;; rebuild/magicsh/posix/builtins/command.rkt
;;;
;;; POSIX `command` utility: bypass shell functions, resolve builtins and PATH
;;; executables, and implement -p/-v/-V inspection.

(require racket/list
         racket/string
         "../../env/config.rkt"
         "../../env/command-spec.rkt"
         "../../env/runtime.rkt"
         "../../env/effective.rkt"
         "../../exec/context.rkt"
         "../../exec/host.rkt"
         "../../exec/lookup.rkt"
         "../../exec/resolve.rkt"
         "../common.rkt")

(provide make-builtin-command builtin-command)

(define default-posix-path "/usr/bin:/bin")

(define (command-lookup cfg env cwd name)
  ;; Returns (values kind detail path):
  ;;   'builtin  detail = command-spec
  ;;   'function detail = command-spec
  ;;   'external detail = program string, path = resolved executable
  ;;   'missing  detail = name
  (define-values (kind detail) (classify-command cfg name))
  (case kind
    [(external)
     (define exe (resolve-executable detail env cwd))
     (if exe
         (values 'external detail exe)
         (values 'missing detail #f))]
    [(in-process)
     (cond
       [(not (command-spec? detail)) (values 'missing name #f)]
       [else
        (case (command-spec-kind detail)
          [(builtin) (values 'builtin detail #f)]
          [(shell-function sh-def composition) (values 'function detail #f)]
          [else (values 'builtin detail #f)])])]
    [else (values 'missing detail #f)]))

(define (spawn-command-external ctx argv env cwd)
  (define host (sh-ctx-host ctx))
  (define status
    ((host-spawn-external host) argv env cwd (sh-ctx-io ctx)))
  (values (sh-ctx-add-effect ctx 'process/spawn argv) status))

(define (invoke-command-bypass ctx argv use-default-path? lookup-builtin)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define env0 (effective-process-env cfg rt))
  (define env
    (if use-default-path?
        (hash-set env0 "PATH" default-posix-path)
        env0))
  (define cwd (runtime-env-cwd rt))
  (define name (car argv))
  (define-values (kind detail exe) (command-lookup cfg env cwd name))
  (case kind
    [(missing)
     (write-err ctx (format "command: ~a: not found\n" name))
     (values ctx 127)]
    [(builtin)
     (define id (command-spec-payload detail))
     (define h (and (symbol? id) (lookup-builtin id)))
     (if h
         (h (cdr argv) ctx)
         (begin
           (write-err ctx (format "command: ~a: builtin unavailable\n" name))
           (values ctx 127)))]
    [(function)
     ;; `command` suppresses shell function lookup.  Fall back to a builtin of
     ;; the same name when one exists, otherwise search PATH externally.
     (define id (string->symbol name))
     (define h (lookup-builtin id))
     (cond
       [h (h (cdr argv) ctx)]
       [else
        (spawn-command-external ctx (cons name (cdr argv)) env cwd)])]
    [(external)
     (spawn-command-external ctx (cons detail (cdr argv)) env cwd)]))

(define (builtin-command lookup-builtin argv ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (define cwd (runtime-env-cwd rt))
  (define (parse-opts rest use-p? mode)
    (cond
      [(null? rest) (values use-p? mode '())]
      [(string=? (car rest) "--")
       (values use-p? mode (cdr rest))]
      [(and (> (string-length (car rest)) 1)
            (char=? (string-ref (car rest) 0) #\-)
            (not (member (car rest) '("-p" "-v" "-V"))))
       ;; combined short flags like -pv
       (define chars (string->list (substring (car rest) 1)))
       (let loop ([cs chars] [p? use-p?] [m mode] [ok? #t])
         (cond
           [(null? cs)
            (if ok?
                (let-values ([(up um rest*) (parse-opts (cdr rest) p? m)])
                  (values up um rest*))
                (values #f #f 'error))]
           [(char=? (car cs) #\p)
            (loop (cdr cs) #t m ok?)]
           [(char=? (car cs) #\v)
            (loop (cdr cs) p? 'v ok?)]
           [(char=? (car cs) #\V)
            (loop (cdr cs) p? 'V ok?)]
           [else
            (write-err ctx (format "command: invalid option: -~a\n" (car cs)))
            (loop (cdr cs) p? m #f)]))]
      [(string=? (car rest) "-p")
       (parse-opts (cdr rest) #t mode)]
      [(string=? (car rest) "-v")
       (parse-opts (cdr rest) use-p? 'v)]
      [(string=? (car rest) "-V")
       (parse-opts (cdr rest) use-p? 'V)]
      [else (values use-p? mode rest)]))
  (define-values (use-p? mode args) (parse-opts argv #f 'exec))
  (cond
    [(eq? args 'error) (values ctx 2)]
    [(eq? mode 'exec)
     (cond
       [(null? args) (values ctx 0)]
       [else (invoke-command-bypass ctx args use-p? lookup-builtin)])]
    [else
     (define cfg (sh-ctx-config ctx))
     (define rt (sh-ctx-runtime ctx))
     (define env0 (effective-process-env cfg rt))
     (define env (if use-p? (hash-set env0 "PATH" default-posix-path) env0))
     (define cwd (runtime-env-cwd rt))
     (define ok?
       (for/fold ([found-all? #t]) ([name (in-list args)])
         (define-values (kind detail exe) (command-lookup cfg env cwd name))
         (case kind
           [(missing)
            (when (eq? mode 'V)
              (write-err ctx (format "~a: not found\n" name)))
            #f]
           [(builtin)
            (if (eq? mode 'v)
                (write-out ctx (format "~a\n" name))
                (write-out ctx (format "~a: shell builtin\n" name)))
            found-all?]
           [(function)
            (if (eq? mode 'v)
                (write-out ctx (format "~a\n" name))
                (write-out ctx (format "~a: shell function\n" name)))
            found-all?]
           [(external)
            (if (eq? mode 'v)
                (write-out ctx (format "~a\n" exe))
                (write-out ctx (format "~a: ~a\n" name exe)))
            found-all?])))
     (values ctx (if ok? 0 127))]))

(define (make-builtin-command lookup-builtin)
  (λ (argv ctx)
    (builtin-command lookup-builtin argv ctx)))
