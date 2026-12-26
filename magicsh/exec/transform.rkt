#lang racket

;;; magicsh/exec/transform.rkt
;;;
;;; Compile complete shell surface syntax ASTs into first-class computations.
;;; Control flow uses Racket if/let/recursion; shell functions are stored in
;;; config-env as serializable shell-function command-specs and compiled in
;;; the session cache.

(require racket/list
         racket/string
         racket/port
         "../ast/model.rkt"
         "../syntax/parser.rkt"
         "../posix/pattern.rkt"
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../env/warnings.rkt"
         "../posix/options.rkt"
         "../syntax/arithmetic.rkt"
         "assign.rkt"
         "context.rkt"
         "computation.rkt"
         "control.rkt"
         "expand.rkt"
         "lookup.rkt"
         "pipeline.rkt"
         "../posix/alias.rkt"
         "worker-job.rkt"
         "host.rkt"
         "io.rkt"
         "../os/process-ops.rkt"
         "../syntax/display.rkt")

(provide
 program->computation
 source->computation
 pipeline-ast->computation
 command-ast->computation
 comp->direct-command
 shell-function-spec->handler)

;; ── helpers ───────────────────────────────────────────────────────────

(define (finish-status ctx status)
  (values (sh-ctx-with-status ctx status) status))

(define (maybe-errexit-exit! ctx status)
  (when (and (not (zero? status))
             (not (current-errexit-suppressed?))
             (shell-option-enabled? (sh-ctx-runtime ctx) 'errexit))
    (raise (shell-exit (format "errexit: status ~a" status)
                       (current-continuation-marks)
                       status
                       ctx))))

(define (command-negated? cmd)
  (cond
    [(simple-command? cmd) (simple-command-negated? cmd)]
    [(compound-command? cmd) (compound-command-negated? cmd)]
    [(if-command? cmd) (if-command-negated? cmd)]
    [(for-command? cmd) (for-command-negated? cmd)]
    [(while-command? cmd) (while-command-negated? cmd)]
    [(case-command? cmd) (case-command-negated? cmd)]
    [(arith-command? cmd) (arith-command-negated? cmd)]
    [(arith-for-command? cmd) (arith-for-command-negated? cmd)]
    [else #f]))

(define (pipeline-negated? pl)
  (and (pair? (pipeline-commands pl))
       (command-negated? (car (pipeline-commands pl)))))

;; Parser attaches a leading `!` to the first command of a pipeline.  POSIX
;; applies it to the status of the whole pipeline, not just stage 0.  Remove
;; the command-local flag so stage planning does not negate one stage; the
;; pipeline computation wraps the final status once.
(define (strip-command-negation cmd)
  (cond
    [(simple-command? cmd)
     (struct-copy simple-command cmd [negated? #f])]
    [(compound-command? cmd)
     (struct-copy compound-command cmd [negated? #f])]
    [(if-command? cmd)
     (struct-copy if-command cmd [negated? #f])]
    [(for-command? cmd)
     (struct-copy for-command cmd [negated? #f])]
    [(while-command? cmd)
     (struct-copy while-command cmd [negated? #f])]
    [(case-command? cmd)
     (struct-copy case-command cmd [negated? #f])]
    [(arith-command? cmd)
     (struct-copy arith-command cmd [negated? #f])]
    [(arith-for-command? cmd)
     (struct-copy arith-for-command cmd [negated? #f])]
    [else cmd]))

(define (source->computation source)
  (program->computation (parse-shell source)))

(define (comp->direct-command comp name)
  (direct-command
   name
   '()
   (λ (_args ctx) (run-comp comp ctx))
   #f
   '()))

;; ── leaf pipeline execution ───────────────────────────────────────────

(define (leaf-pipeline-comp pl background? description)
  (make-comp
   (λ (ctx)
     (run-pipeline! pl ctx background?))
   description))

;; ── compilation of command ASTs ───────────────────────────────────────

(define (program->computation program)
  (define line-comps (map command-line->comp program))
  (make-comp
   (λ (ctx)
     (let loop ([cs line-comps]
                [ctx ctx]
                [status (sh-ctx-status ctx)])
       (cond
         [(null? cs) (values ctx status)]
         [(shell-option-enabled? (sh-ctx-runtime ctx) 'noexec)
          (loop (cdr cs) ctx status)]
         [else
          (define-values (ctx* status*) (run-comp (car cs) ctx))
          (loop (cdr cs) ctx* status*)])))
   (string-join (map (λ (c) (comp-description c)) line-comps) "; ")))

(define (plain-unquoted-command-name wt)
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap (λ (p)
                 (and (lit? p)
                      (not (lit-quoted? p))
                      (positive? (string-length (lit-text p)))))
               ps)
       (apply string-append (map lit-text ps))))

;; A single background pipeline whose stages all statically resolve to
;; external programs can keep the existing real OS pipeline fast path (no
;; worker startup cost, multi-pid `$!`).  Anything else runs in a worker.
(define (external-background-pipeline? pl ctx)
  (define cfg (sh-ctx-config ctx))
  (define rt (sh-ctx-runtime ctx))
  (and (not (pipeline-negated? pl))
       (pair? (pipeline-commands pl))
       (andmap
        (λ (cmd)
          (and (simple-command? cmd)
               (not (simple-command-negated? cmd))
               (let ([ws (simple-command-words cmd)])
                 (and (pair? ws)
                      (let ([name (plain-unquoted-command-name (car ws))])
                        (and name
                             (not (runtime-env-alias-ref rt name))
                             (let-values ([(kind _detail)
                                           (classify-command cfg name)])
                               (eq? kind 'external))))))))
        (pipeline-commands pl))))

(define (background-line-comp cl)
  (define items (command-line-items cl))
  (define body-cl (command-line items #f))
  (define description
    (string-append (command-line->display body-cl) " &"))
  (define fallback-comp (delay (program->computation (list body-cl))))
  (define fast-pipeline
    (and (= (length items) 1)
         (eq? (caar items) 'start)
         (cdar items)))
  (make-comp
   (λ (ctx)
     (cond
       [(and (process-ops? (host-process-ops (sh-ctx-host ctx)))
             fast-pipeline
             (external-background-pipeline? fast-pipeline ctx))
        (run-comp (pipeline->comp fast-pipeline #t) ctx)]
       [(process-ops? (host-process-ops (sh-ctx-host ctx)))
        (with-handlers
            ([exn:fail?
              (λ (e)
                (io-write-err (sh-ctx-io ctx)
                              (format "magicsh: cannot run background job: ~a\n"
                                      (exn-message e)))
                (values (sh-ctx-with-status ctx 2) 2))])
          (run-background-worker-line! cl ctx))]
       [else
        ;; Restricted host without process-ops: no job table/pgroup; keep the
        ;; legacy detached-thread fallback.
        (define bg-ctx ctx)
        (define comp (force fallback-comp))
        (thread
         (λ ()
           (with-handlers
               ([exn:fail?
                 (λ (e)
                   (with-handlers ([exn? void])
                     (io-write-err
                      (sh-ctx-io bg-ctx)
                      (format "magicsh: background job failed: ~a\n"
                              (exn-message e)))))])
             (run-comp comp bg-ctx))))
        (values (sh-ctx-with-status ctx 0) 0)]))
   description))

(define (command-line->comp cl)
  (define items (command-line-items cl))
  (if (command-line-background? cl)
      (background-line-comp cl)
      (make-comp
       (λ (ctx)
         (let loop ([items items]
                    [ctx ctx]
                    [status (sh-ctx-status ctx)])
           (cond
             [(null? items)
              (values ctx status)]
             [else
              (define conn (caar items))
              (define last? (null? (cdr items)))
              (define pl (cdar items))
              (define run?
                (case conn
                  [(start) #t]
                  [(and) (zero? status)]
                  [(or) (not (zero? status))]
                  [else #f]))
              (if run?
                  (let-values
                      ([(ctx* status*)
                        (parameterize
                            ([current-errexit-suppressed?
                              (or (current-errexit-suppressed?)
                                  (not last?)
                                  (pipeline-negated? pl))])
                          (run-comp (pipeline->comp pl #f) ctx))])
                    (when (and last?
                               (not (pipeline-negated? pl))
                               (not (current-errexit-suppressed?)))
                      (maybe-errexit-exit! ctx* status*))
                    (loop (cdr items) ctx* status*))
                  (loop (cdr items) ctx status))])))
       "")))

(define (pipeline->comp pl background?)
  (define stderr-pipes (pipeline-stderr-pipes pl))
  (define negated? (pipeline-negated? pl))
  (define raw-cmds (pipeline-commands pl))
  (define cmds
    (if (and negated? (pair? raw-cmds))
        (cons (strip-command-negation (car raw-cmds)) (cdr raw-cmds))
        raw-cmds))
  (define ast-cmds
    (for/list ([cmd (in-list cmds)])
      (define comp (stage-command->comp cmd))
      (cond
        [comp
         (comp->direct-command comp
                               (or (comp-description comp) "compound"))]
        [else cmd])))
  (define pl* (pipeline ast-cmds stderr-pipes))
  (define base (leaf-pipeline-comp pl* background? (pipeline->display pl*)))
  ;; Background `!` normally applies to the job's eventual status, which the
  ;; job table does not record separately; keep the immediate line status 0.
  (if (and negated? (not background?))
      (comp-negate base)
      base))

;; Returns #f for plain simple/direct commands handled directly by pipeline.
(define (stage-command->comp cmd)
  (cond
    [(or (simple-command? cmd) (direct-command? cmd)) #f]
    [(compound-command? cmd) (compound-command->comp cmd)]
    [(if-command? cmd) (if-command->comp cmd)]
    [(for-command? cmd) (for-command->comp cmd)]
    [(while-command? cmd) (while-command->comp cmd)]
    [(case-command? cmd) (case-command->comp cmd)]
    [(arith-command? cmd) (arith-command->comp cmd)]
    [(arith-for-command? cmd) (arith-for-command->comp cmd)]
    [(function-def? cmd) (function-def->comp cmd)]
    [else (error 'stage-command->comp "unknown command: ~a" cmd)]))

(define (comp-with-redirs comp redirs)
  (if (null? redirs)
      comp
      (make-comp
       (λ (ctx) (run-comp-with-redirs comp redirs ctx))
       (format "~a (redirs)" (comp-description comp)))))

(define (wrap-comp comp redirs negated?)
  (define c (comp-with-redirs comp redirs))
  (if negated? (comp-negate c) c))

(define (lines->comp lines)
  (program->computation lines))

;; ── control flow ──────────────────────────────────────────────────────

(define (run-loop-step comp ctx)
  (with-handlers
      ([shell-break?
        (λ (e)
          (define levels (shell-break-levels e))
          (define ctx* (shell-break-ctx e))
          (if (> levels 1)
              (raise-break! (sub1 levels) ctx*)
              (values ctx* 0 'break)))]
       [shell-continue?
        (λ (e)
          (define levels (shell-continue-levels e))
          (define ctx* (shell-continue-ctx e))
          (if (> levels 1)
              (raise-continue! (sub1 levels) ctx*)
              (values ctx* 0 'continue)))])
    (parameterize ([current-loop-depth (add1 (current-loop-depth))])
      (define-values (ctx* status) (run-comp comp ctx))
      (values ctx* status 'normal))))

(define (compound-command->comp cmd)
  (define body (lines->comp (compound-command-lines cmd)))
  (define core
    (if (eq? (compound-command-kind cmd) 'subshell)
        (comp-subshell body)
        body))
  (wrap-comp core (compound-command-redirs cmd)
             (compound-command-negated? cmd)))

(define (if-command->comp cmd)
  (define branches
    (for/list ([b (in-list (if-command-branches cmd))])
      (cons (lines->comp (car b)) (lines->comp (cdr b)))))
  (define else-comp
    (and (if-command-else-lines cmd)
         (lines->comp (if-command-else-lines cmd))))
  (define core
    (make-comp
     (λ (ctx)
       (let loop ([bs branches] [ctx ctx])
         (cond
           [(null? bs)
            (if else-comp
                (run-comp else-comp ctx)
                (finish-status ctx 0))]
           [else
            (define-values (ctx* cond-status)
              (parameterize ([current-errexit-suppressed? #t])
                (run-comp (caar bs) ctx)))
            (if (zero? cond-status)
                (run-comp (cdar bs) ctx*)
                (loop (cdr bs) ctx*))])))
     "if ... fi"))
  (wrap-comp core (if-command-redirs cmd) (if-command-negated? cmd)))

(define (for-command->comp cmd)
  (define var (for-command-var cmd))
  (define words (for-command-words cmd))
  (define body-comp (lines->comp (for-command-body cmd)))
  (define core
    (make-comp
     (λ (ctx)
       (define rt (sh-ctx-runtime ctx))
       (define-values (iterable ctx0)
         (if (eq? words 'default)
             (values (runtime-env-args rt) ctx)
             (expand-words/ctx-result words ctx)))
       (let loop ([rest iterable] [ctx ctx0] [last-status 0])
         (cond
           [(null? rest) (finish-status ctx last-status)]
           [else
            (define cfg* (assign-var (sh-ctx-config ctx)
                                     (sh-ctx-runtime ctx)
                                     var (car rest)
                                     ctx))
            (define ctx-entry (sh-ctx-with-config ctx cfg*))
            (define-values (ctx-body body-status flow)
              (run-loop-step body-comp ctx-entry))
            (case flow
              [(break) (finish-status ctx-body 0)]
              [else (loop (cdr rest) ctx-body body-status)])])))
     "for ... done"))
  (wrap-comp core (for-command-redirs cmd) (for-command-negated? cmd)))

(define (while-command->comp cmd)
  (define kind (while-command-kind cmd))
  (define cond-comp (lines->comp (while-command-condition cmd)))
  (define body-comp (lines->comp (while-command-body cmd)))
  (define (continues? status)
    (if (eq? kind 'while) (zero? status) (not (zero? status))))
  (define core
    (make-comp
     (λ (ctx)
       (let loop ([ctx ctx] [last-status 0])
         (define-values (ctx-cond cond-status cond-flow)
           (parameterize ([current-errexit-suppressed? #t])
             (run-loop-step cond-comp ctx)))
         (cond
           [(eq? cond-flow 'break) (finish-status ctx-cond 0)]
           [(eq? cond-flow 'continue) (loop ctx-cond last-status)]
           [(not (continues? cond-status)) (finish-status ctx-cond last-status)]
           [else
            (define-values (ctx-body body-status body-flow)
              (run-loop-step body-comp ctx-cond))
            (case body-flow
              [(break) (finish-status ctx-body 0)]
              [(continue) (loop ctx-body last-status)]
              [else (loop ctx-body body-status)])])))
     (format "~a ... done" kind)))
  (wrap-comp core (while-command-redirs cmd) (while-command-negated? cmd)))

(define (case-command->comp cmd)
  (define subject-wt (case-command-word cmd))
  (define clauses
    (for/list ([cl (in-list (case-command-clauses cmd))])
      (cons (car cl)
            (if (null? (cdr cl))
                #f
                (lines->comp (cdr cl))))))
  (define core
    (make-comp
     (λ (ctx)
       (define-values (subject ctx1)
         (expand-word-token->string/ctx-result subject-wt ctx))
       (let loop ([cls clauses] [ctx ctx1])
         (cond
           [(null? cls) (finish-status ctx 0)]
           [else
            (define-values (matched? ctx2)
              (for/fold ([hit? #f] [c ctx])
                        ([p (in-list (car (car cls)))])
                (define-values (ptext c*) (expand-word-token->string/ctx-result p c))
                (values (or hit? (glob-match? ptext subject)) c*)))
            (cond
              [matched?
               (if (cdr (car cls))
                   (run-comp (cdr (car cls)) ctx2)
                   (finish-status ctx2 0))]
              [else (loop (cdr cls) ctx2)])])))
     "case ... esac"))
  (wrap-comp core (case-command-redirs cmd) (case-command-negated? cmd)))

;; ── arithmetic command ────────────────────────────────────────────────

(define (eval-arith-ctx source ctx)
  ;; Evaluate arithmetic source against ctx's config/runtime and apply any
  ;; variable assignments back to config-env.  Returns (values ctx' value).
  (define-values (expanded ctx0) (expand-word-fragment/ctx-result source ctx))
  (define cfg (sh-ctx-config ctx0))
  (define rt (sh-ctx-runtime ctx0))
  (define-values (val overrides)
    (eval-arith expanded (λ (name) (shell-var-value cfg rt name))))
  (define cfg*
    (for/fold ([c cfg]) ([(name v) (in-hash overrides)])
      (assign-var c rt name (number->string v) ctx0)))
  (define ctx1 (sh-ctx-with-config ctx0 cfg*))
  (define ctx2 (sh-ctx-add-effect ctx1 'arith/eval
                                  (list source val (hash->list overrides))))
  (values ctx2 val))

(define (arith-command->comp cmd)
  (define source (arith-command-source cmd))
  (define core
    (make-comp
     (λ (ctx)
       (define-values (ctx* val) (eval-arith-ctx source ctx))
       (finish-status ctx* (if (= val 0) 1 0)))
     (format "(( ~a ))" source)))
  (wrap-comp core (arith-command-redirs cmd) (arith-command-negated? cmd)))

(define (arith-for-command->comp cmd)
  (define init (arith-for-command-init cmd))
  (define test (arith-for-command-cond cmd))
  (define update (arith-for-command-update cmd))
  (define body-comp (lines->comp (arith-for-command-body cmd)))
  (define (run-step-expr source ctx default-val)
    (if (string=? (string-trim source) "")
        (values ctx default-val)
        (eval-arith-ctx source ctx)))
  (define core
    (make-comp
     (λ (ctx)
       (define-values (ctx0 _v0) (run-step-expr init ctx 0))
       (let loop ([ctx ctx0] [last-status 0])
         (define-values (ctx-c cond-val) (run-step-expr test ctx 1))
         (if (= cond-val 0)
             (finish-status ctx-c last-status)
             (let-values ([(ctx-body body-status flow)
                           (run-loop-step body-comp ctx-c)])
               (case flow
                 [(break) (finish-status ctx-body 0)]
                 [(continue)
                  (define-values (ctx-up _) (run-step-expr update ctx-body 0))
                  (loop ctx-up last-status)]
                 [else
                  (define-values (ctx-up _) (run-step-expr update ctx-body 0))
                  (loop ctx-up body-status)])))))
     "for ((...))"))
  (wrap-comp core (arith-for-command-redirs cmd)
             (arith-for-command-negated? cmd)))

;; ── shell functions ───────────────────────────────────────────────────

(define (function-def->comp cmd)
  (define name (function-def-name cmd))
  (define body (function-def-body cmd))
  (define key (string->symbol name))
  (define spec
    (make-shell-function-spec name body #:env-effect 'config-def))
  (make-comp
   (λ (ctx)
     (define cfg0 (sh-ctx-config ctx))
     (define old-def (config-env-def-entry cfg0 key))
     (define old-binding (config-env-binding-entry cfg0 name))
     (define cfg1 (config-env-set-def cfg0 key spec))
     (define cfg2 (config-env-bind-shell-command cfg1 name key))
     (when (shell-option-enabled? (sh-ctx-runtime ctx) 'warn-overrides)
       (for ([line (in-list
                    (append
                     (entry-override-warning-lines
                      'shell-function 'defs key old-def
                      (config-env-def-entry cfg2 key)
                      #:even-if-equal? #t)
                     (entry-override-warning-lines
                      'shell-function 'bindings name old-binding
                      (config-env-binding-entry cfg2 name))))])
         (io-write-err (sh-ctx-io ctx) line)))
     (define ctx* (sh-ctx-with-config ctx cfg2))
     (finish-status (sh-ctx-add-effect ctx* 'config/define-function name) 0))
   (format "~a()" name)))

;; Handler for command-spec kind='shell-function.  argv excludes command name.
(define (shell-function-spec->handler spec)
  (define src (command-spec-payload spec))
  (define body (shell-function-source-body src))
  (define body-comp (single-command->comp body))
  (λ (args ctx)
    (define caller-args (runtime-env-args (sh-ctx-runtime ctx)))
    (define entry-ctx
      (sh-ctx-with-runtime
       ctx
       (runtime-env-with-args (sh-ctx-runtime ctx) args)))
    (define-values (ctx* status)
      (parameterize ([current-return-depth (add1 (current-return-depth))])
        (with-handlers
            ([shell-return?
              (λ (e)
                (values (shell-return-ctx e) (shell-return-code e)))])
          (run-comp body-comp entry-ctx))))
    (define rt* (runtime-env-with-args (sh-ctx-runtime ctx*) caller-args))
    (define ctx-out (sh-ctx-with-runtime ctx* rt*))
    (values (sh-ctx-with-status ctx-out status) status)))

;; ── entry helpers ─────────────────────────────────────────────────────

(define (single-command->comp cmd)
  (cond
    [(or (simple-command? cmd) (direct-command? cmd))
     (pipeline->comp (pipeline (list cmd) '()) #f)]
    [else
     (or (stage-command->comp cmd)
         (error 'single-command->comp "cannot compile command: ~a" cmd))]))

(define (pipeline-ast->computation pl [background? #f])
  (pipeline->comp pl background?))

(define (command-ast->computation cmd)
  (single-command->comp cmd))
