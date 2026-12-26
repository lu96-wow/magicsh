#lang racket

;;; magicsh/exec/builtin-jobs.rkt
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
         "../posix/traps.rkt"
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

;; Parse POSIX jobs options: [-l | -p] [--] [job_id ...].
(define (parse-jobs-args argv ctx)
  (let loop ([rest argv] [long? #f] [pids? #f] [specs '()]
             [options? #t] [ok? #t])
    (cond
      [(null? rest) (values long? pids? (reverse specs) ok?)]
      [(and options? (string=? (car rest) "--"))
       (loop (cdr rest) long? pids? specs #f ok?)]
      [(and options?
            (> (string-length (car rest)) 1)
            (string=? (substring (car rest) 0 1) "-"))
       (define arg (car rest))
       (define chars (string->list (substring arg 1)))
       (define-values (long?* pids?* ok?*)
         (for/fold ([l? long?] [p? pids?] [ok? ok?])
                   ([ch (in-list chars)])
           (cond
             [(char=? ch #\l) (values #t p? ok?)]
             [(char=? ch #\p) (values l? #t ok?)]
             [else
              (write-err ctx (format "jobs: invalid option: -~a\n" ch))
              (values l? p? #f)])))
       (loop (cdr rest) long?* pids?* specs options? ok?*)]
      [else
       (loop (cdr rest) long? pids? (cons (car rest) specs) options? ok?)])))

(define (builtin-jobs argv ctx)
  (define jr (ctx-job-runtime ctx))
  (cond
    [(not jr) (values ctx 0)]
    [else
     (define-values (long? pids? specs ok?) (parse-jobs-args argv ctx))
     (cond
       [(not ok?) (values ctx 2)]
       [else
        (reap-jobs! jr)
        (cond
          [(null? specs)
           (for ([line (in-list (runtime-job-lines jr
                                                   #:long? long?
                                                   #:pids-only? pids?))])
             (write-out ctx (string-append line "\n")))
           (runtime-prune-done! jr)
           (values ctx 0)]
          [else
           (define-values (selected found-all?)
             (let loop ([ss specs] [acc '()] [ok? #t])
               (cond
                 [(null? ss)
                  (values (sort (remove-duplicates acc eq?) < #:key job-id)
                          ok?)]
                 [else
                  (define job (runtime-select-job jr (car ss)))
                  (cond
                    [job (loop (cdr ss) (cons job acc) ok?)]
                    [else
                     (write-err ctx (format "jobs: no such job: ~a\n" (car ss)))
                     (loop (cdr ss) acc #f)])])))
           (for ([line (in-list (runtime-job-lines jr
                                                   #:jobs selected
                                                   #:long? long?
                                                   #:pids-only? pids?))])
             (write-out ctx (string-append line "\n")))
           (runtime-prune-done! jr)
           (values ctx (if found-all? 0 1))])])]))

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

;; POSIX wait operands are PIDs; job_id operands use the % prefix.  A bare
;; numeric operand is a PID, not a job-table id.
(define (wait-select-job jr spec)
  (cond
    [(or (string-prefix? spec "%")
         (string-prefix? spec "pid:"))
     (runtime-select-job jr spec)]
    [else
     (define n (string->number spec))
     (and n
          (exact-integer? n)
          (runtime-find-job-by-pid jr (inexact->exact n)))]))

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
          ;; POSIX: wait with no operands waits for all children and returns 0,
          ;; unless a trapped signal interrupts the wait (then 128+signo and
          ;; the trap action runs at the enclosing computation boundary).
          (let loop-jobs ([js (runtime-jobs-list jr)])
            (cond
              [(null? js) (values ctx 0)]
              [else
               (define j (car js))
               (cond
                 [(eq? (job-state j) 'done) (loop-jobs (cdr js))]
                 [else
                  (define-values (s _)
                    (runtime-wait-job! jr (job-id j) ops))
                  (if (signal-inbox-nonempty?)
                      (values ctx s)
                      (loop-jobs (cdr js)))])]))]
         [else
          (define status 0)
          (let loop-specs ([specs argv])
            (cond
              [(or (null? specs) (signal-inbox-nonempty?))
               (values ctx status)]
              [else
               (define spec (car specs))
               (define job (wait-select-job jr spec))
               (cond
                 [(not job)
                  (write-err ctx (format "wait: no such job: ~a\n" spec))
                  (set! status 127)
                  (loop-specs (cdr specs))]
                 [else
                  (define-values (s _)
                    (runtime-wait-job! jr (job-id job) ops))
                  (set! status s)
                  (loop-specs (cdr specs))])]))]))]))

;; Parse POSIX kill options: -s SIGNAL, -SIGNAL, --.  `kill -l [status]` is
;; handled separately by builtin-kill.
(define (parse-kill-args argv ctx)
  (let loop ([rest argv]
             [sig SIGTERM]
             [targets '()]
             [options? #t]
             [err #f])
    (cond
      [(null? rest)
       (values sig (reverse targets) err)]
      [else
       (define arg (car rest))
       (cond
         [(and options? (string=? arg "--"))
          (loop (cdr rest) sig targets #f err)]
         [(and options? (string=? arg "-s"))
          (if (null? (cdr rest))
              (values sig targets "kill: option requires an argument: -s")
              (let ([n (signal-number (cadr rest))])
                (if n
                    (loop (cddr rest) n targets #t err)
                    (values sig targets
                            (format "kill: invalid signal: ~a" (cadr rest))))))]
         [(and options?
               (> (string-length arg) 1)
               (string=? (substring arg 0 1) "-"))
          (let ([n (signal-number (substring arg 1))])
            (if n
                (loop (cdr rest) n targets #t err)
                (values sig targets
                        (format "kill: invalid signal: ~a" arg))))]
         [else
          (loop (cdr rest) sig (cons arg targets) #t err)])])))

(define (builtin-kill-list ctx args)
  (cond
    [(null? args)
     (for ([row (in-list trap-signal-table)])
       (write-out ctx (format "~a) ~a\n" (car row) (cdr row))))
     (values ctx 0)]
    [(null? (cdr args))
     (define raw (car args))
     (define n (string->number raw))
     (cond
       [(and n (exact-integer? n))
        (define k (if (> n 128) (- n 128) n))
        (define nm (signal-name k))
        (cond
          [nm
           (write-out ctx (format "~a\n" nm))
           (values ctx 0)]
          [else
           (write-err ctx (format "kill: unknown signal: ~a\n" raw))
           (values ctx 1)])]
       [(signal-number raw)
        => (λ (k)
             (write-out ctx (format "~a\n" k))
             (values ctx 0))]
       [else
        (write-err ctx (format "kill: unknown signal: ~a\n" raw))
        (values ctx 1)])]
    [else
     (write-err ctx "kill: -l accepts at most one operand\n")
     (values ctx 1)]))

(define (builtin-kill argv ctx)
  (cond
    [(and (pair? argv) (string=? (car argv) "-l"))
     (builtin-kill-list ctx (cdr argv))]
    [else
     (define-values (sig targets err) (parse-kill-args argv ctx))
     (define jr (ctx-job-runtime ctx))
     (define ops (ctx-process-ops ctx))
     (cond
       [err
        (write-err ctx (format "~a\n" err))
        (values ctx 1)]
       [(null? targets)
        (write-err ctx "kill: usage: kill [-s SIGNAL | -SIGNAL] pid | %job ...\n")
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
               [(not (and pid (exact-integer? pid)))
                (write-err ctx (format "kill: invalid target: ~a\n" target))
                (set! ok? #f)]
               [(not ((process-ops-send-signal! ops)
                      (inexact->exact pid) sig))
                (write-err ctx (format "kill: failed for pid ~a\n" target))
                (set! ok? #f)])]))
        (when jr (reap-jobs! jr))
        (values ctx (if ok? 0 1))])]))
