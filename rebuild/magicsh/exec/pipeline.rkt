#lang racket

;;; rebuild/magicsh/exec/pipeline.rkt
;;;
;;; Stage/pipeline execution over the rebuild IO capability and host boundary.
;;;
;;; The syntax layer is complete; process-level concurrency (OS pipes/job
;;; control) belongs to the host layer and is intentionally represented here
;;; as materialized stage bytes.  Every builtin/external/compound stage still
;;; observes the correct stdin/stdout/stderr redirections, |/|& behavior,
;;; prefix assignments, cwd and derived environment.

(require racket/list
         racket/port
         racket/string
         "../ast/model.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "context.rkt"
         "io.rkt"
         "computation.rkt"
         "expand.rkt"
         "host.rkt"
         "../os/process-ops.rkt"
         "process-pipeline.rkt"
         "stage.rkt")

(provide
 run-pipeline!
 run-comp-with-redirs)

;; ── stage planning/execution ──────────────────────────────────────────

(struct stage-plan
  (kind              ; 'noop | 'command | 'direct
   handler           ; direct-command handler or #f
   handler-args
   program           ; direct-command external program fallback
   argv              ; full expanded argv for 'command
   redirs            ; expanded redirs
   assignments       ; list (name . value) expanded
   negated?
   display-name)
  #:transparent)

(define (simple-command-plan cmd ctx)
  (define words (simple-command-words cmd))
  (define argv (append-map (λ (wt) (expand-word-token/ctx wt ctx)) words))
  (define redirs (expand-redirs/ctx (simple-command-redirs cmd) ctx))
  (define assignments
    (for/list ([a (in-list (simple-command-assignments cmd))])
      (cons (car a) (expand-word-token->string/ctx (cdr a) ctx))))
  (cond
    [(null? argv)
     (stage-plan 'noop #f '() #f '() redirs assignments
                 (simple-command-negated? cmd) "")]
    [else
     (stage-plan 'command #f '() #f argv redirs assignments
                 (simple-command-negated? cmd) (car argv))]))

(define (direct-command-plan cmd ctx)
  (define redirs (expand-redirs/ctx (direct-command-redirs cmd) ctx))
  (stage-plan 'direct
              (direct-command-handler cmd)
              (direct-command-args cmd)
              (direct-command-program cmd)
              '()
              redirs
              '()
              #f
              (direct-command-name cmd)))

(define (command->stage-plan cmd ctx)
  (cond
    [(direct-command? cmd) (direct-command-plan cmd ctx)]
    [(simple-command? cmd) (simple-command-plan cmd ctx)]
    [else (error 'run-pipeline! "stage command must be lowered first: ~s" cmd)]))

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
  (define-values (ctx* status)
    (call-with-stage-io
     ctx (stage-plan-redirs plan) base-read base-write base-err top-io
     (λ (stage-io)
       (define stage-base-ctx (sh-ctx-with-io ctx stage-io))
       (case kind
         [(noop)
          (define cfg* (apply-standalone-assignments base-cfg assignments))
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
          (define stage-cfg (apply-temp-assignments base-cfg assignments))
          (define c0 (sh-ctx-with-config stage-base-ctx stage-cfg))
          (define invoker (sh-ctx-invoker c0))
          (define-values (c1 status1)
            (invoker c0 (stage-plan-argv plan)))
          (define cfg1
            (strip-temp-assignments base-cfg (sh-ctx-config c1) assignments))
          (values (sh-ctx-with-config c1 cfg1) status1)]))))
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
  (define plans (map (λ (cmd) (command->stage-plan cmd ctx)) cmds))
  (cond
    [background?
     (define bg-ctx ctx)
     (thread
      (λ ()
        (with-handlers ([exn? void])
          (run-pipeline-stages plans stderr-pipes bg-ctx))))
     (define ctx0 (sh-ctx-with-status ctx 0))
     (values ctx0 0)]
    [else
     (run-pipeline-stages plans stderr-pipes ctx)]))

(define (run-comp-with-redirs comp redirs ctx)
  (define expanded (expand-redirs/ctx redirs ctx))
  (define top-io (sh-ctx-io ctx))
  (call-with-stage-io
   ctx expanded
   (λ () (io-read top-io))
   (λ (v) (io-write top-io v))
   (λ (v) (io-write-err top-io v))
   top-io
   (λ (stage-io)
     (define c (sh-ctx-with-io ctx stage-io))
     (define-values (c* status) (run-comp comp c))
     ;; Keep runtime/config changes; restore caller's top-level IO capability.
     (values (sh-ctx-with-io c* top-io) status))))
