#lang racket

;;; rebuild/magicsh/exec/builtin-jobs.rkt
;;;
;;; Job-control builtin adapters (jobs/fg/bg/wait/kill) bridging the shell
;;; builtin protocol to the jobs/ domain operations and OS process backend.

(require racket/list
         racket/string
         "context.rkt"
         "io.rkt"
         "host.rkt"
         "../os/signals.rkt"
         "../os/process-ops.rkt"
         "../os/linux/signal.rkt"
         "../jobs/table.rkt"
         "../jobs/select.rkt"
         "../jobs/reap.rkt"
         "../jobs/operations.rkt")

(provide builtin-jobs builtin-fg builtin-bg builtin-wait builtin-kill)

(define (write-out ctx v)
  (io-write (sh-ctx-io ctx) v))

(define (write-err ctx v)
  (io-write-err (sh-ctx-io ctx) v))

(define (ordinary-exn? e)
  (and (exn? e)
       (not (shell-interrupted? e))
       (not (shell-signaled? e))))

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

