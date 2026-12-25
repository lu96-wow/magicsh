#lang racket

;;; magicsh/exec/pipeline.rkt
;;;
;;; Stage/pipeline execution over the IO capability and host boundary.
;;;
;;; Reference/fallback backend for hosts without process-ops: stages run
;;; sequentially with materialized stdout bytes.  Stage planning/expansion/
;;; assignment semantics are shared with the process backend in stage.rkt;
;;; process-level concurrency (OS pipes/pgroups/job control) belongs to
;;; process-pipeline.rkt.  Background lines here are restricted-host
;;; detached threads (no job table / `$!` / jobs/fg/bg/wait).

(require racket/list
         racket/port
         racket/string
         "../ast/model.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../posix/options.rkt"
         "context.rkt"
         "io.rkt"
         "computation.rkt"
         "expand.rkt"
         "host.rkt"
         "../os/process-ops.rkt"
         "process-pipeline.rkt"
         "trace.rkt"
         "stage.rkt")

(provide
 run-pipeline!
 run-comp-with-redirs)

;; ── stage planning/execution ──────────────────────────────────────────

(define (command->stage-plan cmd ctx)
  (plan-basic-stage cmd ctx))

(define (run-stage plan i n stderr-pipes ctx prev-bytes)
  (define top-io (sh-ctx-io ctx))
  (define last? (= i (sub1 n)))
  (define pipe-stderr? (and (not last?)
                            (< i (length stderr-pipes))
                            (list-ref stderr-pipes i)))
  (define capture (and (not last?) (open-output-string)))
  (define base-read
    (if (> i 0)
        (bytes-reader (or prev-bytes #""))
        (λ () (io-read top-io))))
  (define base-write
    (if last?
        (λ (v) (io-write top-io v))
        (λ (v) (io-write-value! capture v))))
  (define base-err
    (if (and (not last?) pipe-stderr?)
        base-write
        (λ (v) (io-write-err top-io v))))
  (define kind (stage-plan-kind plan))
  (define assignments (stage-plan-assignments plan))
  (define base-cfg (sh-ctx-config ctx))
  (define trace-items
    (case kind
      [(command) (stage-plan-argv plan)]
      [(direct)
       (define program (stage-plan-program plan))
       (if program
           (cons program (stage-plan-handler-args plan))
           '())]
      [else '()]))
  (maybe-trace-command ctx trace-items assignments)
  (define-values (ctx* status)
    (call-with-stage-io
     ctx (stage-plan-redirs plan) base-read base-write base-err top-io
     #:read-buffer (if (zero? i) (io-read-buffer top-io) (io-new-read-buffer))
     (λ (stage-io)
       (define stage-base-ctx (sh-ctx-with-io ctx stage-io))
       (case kind
         [(noop)
          (define cfg* (apply-standalone-assignments
                        base-cfg (sh-ctx-runtime stage-base-ctx) assignments))
          (define c (sh-ctx-with-config stage-base-ctx cfg*))
          (values c 0)]
         [(direct)
          (define handler (stage-plan-handler plan))
          (cond
            [(procedure? handler)
             (handler (stage-plan-handler-args plan) stage-base-ctx)]
            [else
             (define program (or (stage-plan-program plan) ""))
             (define invoker (sh-ctx-invoker stage-base-ctx))
             (invoker stage-base-ctx
                      (cons program (stage-plan-handler-args plan)))])]
         [(command)
          (define argv (stage-plan-argv plan))
          (run-inproc-stage!
           argv (stage-plan-special? plan) assignments stage-base-ctx
           (λ (c) ((sh-ctx-invoker c) c argv)))]))))
  (define top-io-ctx (sh-ctx-with-io ctx* top-io))
  (define effective-status
    (if (stage-plan-negated? plan)
        (if (zero? status) 1 0)
        status))
  (define ctx-final (sh-ctx-with-status top-io-ctx effective-status))
  (define out-bytes
    (cond
      [last? #f]
      [else
       (define b (string->bytes/utf-8 (get-output-string capture)))
       (close-port-silently! capture)
       b]))
  (values ctx-final effective-status out-bytes))

(define (pipeline-status ctx statuses)
  ;; statuses are in stage order.
  (pipeline-exit-status (shell-option-enabled? (sh-ctx-runtime ctx) 'pipefail)
                        statuses))

(define (run-pipeline-stages plans stderr-pipes ctx)
  (define n (length plans))
  (let loop ([i 0] [ctx ctx] [prev-bytes #f] [status 0])
    (cond
      [(= i n) (values ctx status)]
      [else
       (define-values (ctx* st bytes)
         (run-stage (list-ref plans i) i n stderr-pipes ctx prev-bytes))
       (loop (add1 i) ctx* bytes st)])))

;; ── public entry points ───────────────────────────────────────────────

(define (run-pipeline! pl ctx background?)
  (cond
    [(process-ops? (host-process-ops (sh-ctx-host ctx)))
     (run-process-pipeline! pl ctx background?)]
    [else
     (run-sequential-pipeline! pl ctx background?)]))

(define (run-sequential-pipeline! pl ctx background?)
  (define cmds (pipeline-commands pl))
  (define stderr-pipes (pipeline-stderr-pipes pl))
  (define n (length cmds))
  (define isolated? (> n 1))
  (cond
    [background?
     ;; Restricted-host fallback: without process-ops there is no real
     ;; pgroup/pid/status ownership, so a background line runs on a detached
     ;; Racket thread and returns immediately.  It is not entered in the job
     ;; table, does not update `$!`, and cannot be managed by jobs/fg/bg/wait;
     ;; those require the process backend.  The default Linux host always uses
     ;; the process backend for background work.
     (define-values (plans _ctx)
       (for/fold ([acc '()] [c ctx]) ([cmd (in-list cmds)])
         (define-values (plan c*) (command->stage-plan cmd c))
         (values (append acc (list plan)) c*)))
     (define bg-ctx ctx)
     (thread
      (λ ()
        (with-handlers ([exn?
                         (λ (e)
                           (with-handlers ([exn? void])
                             (io-write-err (sh-ctx-io bg-ctx)
                                           (format "magicsh: background job failed: ~a\n"
                                                   (exn-message e)))))])
          (run-pipeline-stages plans stderr-pipes bg-ctx))))
     (define ctx0 (sh-ctx-with-status ctx 0))
     (values ctx0 0)]
    [else
     ;; Single-stage commands thread expansion assignments into the current
     ;; shell.  Multi-stage pipelines run each stage in an isolated subshell
     ;; environment and do not leak config/runtime changes to the parent.
     (let loop ([cmds cmds] [i 0] [prev-bytes #f] [status 0]
                [statuses '()] [last-ctx ctx])
       (cond
         [(null? cmds)
          (define final-status (pipeline-status ctx (reverse statuses)))
          (define final-ctx
            (if isolated?
                (sh-ctx-restore-isolated ctx last-ctx final-status)
                (sh-ctx-with-status last-ctx final-status)))
          (values final-ctx final-status)]
         [else
          (define base-ctx (if isolated? ctx last-ctx))
          (define-values (plan ctx-plan) (command->stage-plan (car cmds) base-ctx))
          (define-values (ctx* st bytes)
            (run-stage plan i n stderr-pipes ctx-plan prev-bytes))
          (loop (cdr cmds) (add1 i) bytes st (cons st statuses) ctx*)]))]))

(define (run-comp-with-redirs comp redirs ctx)
  (define-values (expanded ctx1) (expand-redirs/ctx-result redirs ctx))
  (define top-io (sh-ctx-io ctx1))
  (call-with-stage-io
   ctx1 expanded
   (λ () (io-read top-io))
   (λ (v) (io-write top-io v))
   (λ (v) (io-write-err top-io v))
   top-io
   #:read-buffer (io-read-buffer top-io)
   (λ (stage-io)
     (define c (sh-ctx-with-io ctx1 stage-io))
     (define-values (c* status) (run-comp comp c))
     ;; Keep runtime/config changes; restore caller's top-level IO capability.
     (values (sh-ctx-with-io c* top-io) status))))
