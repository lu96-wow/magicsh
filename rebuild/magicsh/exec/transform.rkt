#lang racket

;;; rebuild/magicsh/exec/transform.rkt
;;;
;;; Compile complete shell surface syntax ASTs into first-class computations.
;;; Control flow uses Racket if/let/recursion; shell functions are stored in
;;; config-env as serializable shell-function command-specs and compiled in
;;; the session cache.

(require racket/list
         racket/string
         racket/port
         "../syntax/ast.rkt"
         "../syntax/parser.rkt"
         "../syntax/pattern.rkt"
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "context.rkt"
         "computation.rkt"
         "control.rkt"
         "expand.rkt"
         "pipeline.rkt"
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
         [else
          (define-values (ctx* status*) (run-comp (car cs) ctx))
          (loop (cdr cs) ctx* status*)])))
   (string-join (map (λ (c) (comp-description c)) line-comps) "; ")))

(define (command-line->comp cl)
  (define items (command-line-items cl))
  (if (command-line-background? cl)
      (begin
        (unless (and (= (length items) 1)
                     (eq? (caar items) 'start))
          (error 'magicsh
                 "background command lists (&&/||/;) are not supported yet"))
        (pipeline->comp (cdar items) #t))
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
              (define run?
                (case conn
                  [(start) #t]
                  [(and) (zero? status)]
                  [(or) (not (zero? status))]
                  [else #f]))
              (if run?
                  (let-values ([(ctx* status*)
                                (run-comp (pipeline->comp (cdar items) #f) ctx)])
                    (loop (cdr items) ctx* status*))
                  (loop (cdr items) ctx status))])))
       "")))

(define (pipeline->comp pl background?)
  (define stderr-pipes (pipeline-stderr-pipes pl))
  (define ast-cmds
    (for/list ([cmd (in-list (pipeline-commands pl))])
      (define comp (stage-command->comp cmd))
      (cond
        [comp
         (comp->direct-command comp
                               (or (comp-description comp) "compound"))]
        [else cmd])))
  (define pl* (pipeline ast-cmds stderr-pipes))
  (leaf-pipeline-comp pl* background? (pipeline->display pl*)))

;; Returns #f for plain simple/direct commands handled directly by pipeline.
(define (stage-command->comp cmd)
  (cond
    [(or (simple-command? cmd) (direct-command? cmd)) #f]
    [(compound-command? cmd) (compound-command->comp cmd)]
    [(if-command? cmd) (if-command->comp cmd)]
    [(for-command? cmd) (for-command->comp cmd)]
    [(while-command? cmd) (while-command->comp cmd)]
    [(case-command? cmd) (case-command->comp cmd)]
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
              (run-comp (caar bs) ctx))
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
       (define iterable
         (if (eq? words 'default)
             (runtime-env-args rt)
             (append-map (λ (wt) (expand-word-token/ctx wt ctx)) words)))
       (let loop ([rest iterable] [ctx ctx] [last-status 0])
         (cond
           [(null? rest) (finish-status ctx last-status)]
           [else
            (define cfg* (config-env-set-var (sh-ctx-config ctx) var (car rest)))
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
           (run-loop-step cond-comp ctx))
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
       (define subject (expand-word-token->string/ctx subject-wt ctx))
       (define matched
         (for/first ([cl (in-list clauses)]
                     #:when (ormap
                             (λ (p)
                               (glob-match?
                                (expand-word-token->string/ctx p ctx)
                                subject))
                             (car cl)))
           cl))
       (cond
         [(not matched) (finish-status ctx 0)]
         [(not (cdr matched)) (finish-status ctx 0)]
         [else (run-comp (cdr matched) ctx)]))
     "case ... esac"))
  (wrap-comp core (case-command-redirs cmd) (case-command-negated? cmd)))

;; ── shell functions ───────────────────────────────────────────────────

(define (function-def->comp cmd)
  (define name (function-def-name cmd))
  (define body (function-def-body cmd))
  (define key (string->symbol name))
  (define spec
    (make-shell-function-spec name body #:env-effect 'config-def))
  (make-comp
   (λ (ctx)
     (define cfg1 (config-env-set-def (sh-ctx-config ctx) key spec))
     (define cfg2 (config-env-bind-shell-command cfg1 name key))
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
