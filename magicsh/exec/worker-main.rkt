#lang racket

;;; magicsh/exec/worker-main.rkt
;;;
;;; Standalone background shell worker process.  Spawned by exec/worker-job.rkt
;;; through posix_spawn with its own process group.  It reads one serialized
;;; worker request from --spec-fd, rebuilds a fresh config/runtime session,
;;; executes the shell AST in a worker-job process mode, and exits with the
;;; shell status.

(require racket/list
         racket/port
         racket/string
         "worker-protocol.rkt"
         "../ast/io.rkt"
         "../ast/model.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/snapshot.rkt"
         "../racket/context.rkt"
         "../os/signals.rkt"
         "../os/linux/fd.rkt"
         "../os/linux/signal.rkt"
         "io.rkt"
         "host.rkt"
         "runner.rkt"
         "transform.rkt")

(define (die msg)
  (with-handlers ([exn? void])
    (fprintf (current-error-port) "magicsh: background worker: ~a\n" msg)
    (flush-output (current-error-port)))
  (exit 2))

(define (spec-fd-from-args args)
  (let loop ([rest args])
    (cond
      [(null? rest) #f]
      [(string=? (car rest) "--spec-fd")
       (and (pair? (cdr rest))
            (string->number (cadr rest)))]
      [(string-prefix? (car rest) "--spec-fd=")
       (string->number (substring (car rest) 10))]
      [else (loop (cdr rest))])))

(define (read-request)
  (define args (vector->list (current-command-line-arguments)))
  (define spec-fd (spec-fd-from-args args))
  (unless (and spec-fd (exact-integer? spec-fd) (>= spec-fd 0))
    (die "missing --spec-fd argument"))
  (define p (fd->port spec-fd '(read)))
  (define req
    (with-handlers ([exn? (λ (e) (die (format "cannot read request: ~a" (exn-message e))))])
      (read p)))
  (when (eof-object? req) (die "empty request"))
  req)

(define (main)
  (define req (read-request))
  (define-values (lines-n config-n runtime-n)
    (with-handlers ([exn? (λ (e) (die (format "bad request: ~a" (exn-message e))))])
      (worker-payload-from-sexpr req)))
  (define lines
    (with-handlers ([exn? (λ (e) (die (format "bad AST: ~a" (exn-message e))))])
      (sexpr->ast lines-n)))
  (define cfg0
    (with-handlers ([exn? (λ (e) (die (format "bad config-env: ~a" (exn-message e))))])
      (sexpr->config-env config-n)))
  (define rt0
    (with-handlers ([exn? (λ (e) (die (format "bad runtime-env: ~a" (exn-message e))))])
      (worker-sexpr->runtime-env runtime-n)))
  (define rt1 (runtime-env-with-worker-job rt0 #t))
  (define rctx (make-racket-context))
  (define top-io
    (io-ports (current-input-port)
              (current-output-port)
              (current-error-port)
              (tty-fd? 0)
              #f
              (hash)))
  (with-handlers
      ([shell-signaled?
        (λ (e)
          (flush-output (current-output-port))
          (flush-output (current-error-port))
          (exit (+ 128 (shell-signaled-signal e))))]
       [shell-interrupted?
        (λ (e)
          (flush-output (current-output-port))
          (flush-output (current-error-port))
          (exit (+ 128 (shell-interrupted-signal e))))]
       [exn:fail?
        (λ (e)
          (fprintf (current-error-port)
                   "magicsh: background worker: ~a\n" (exn-message e))
          (flush-output (current-output-port))
          (flush-output (current-error-port))
          (exit 2))])
    (define-values (_cfg _rt status _effects)
      (parameterize ([worker-job-signal-mode #t])
        (run-command cfg0 rt1 rctx
                     (program->computation lines)
                     #:io top-io
                     #:host default-host)))
    (flush-output (current-output-port))
    (flush-output (current-error-port))
    (exit status)))

(module+ main
  (main))
