#lang racket

;;; magicsh - compile shell syntax AST into first-class computations
;;;
;;; Control flow is expressed with Racket's own if / named let / recursion;
;;; shell functions are first-class procedures of (argv, ctx).  Only leaf
;;; simple/external commands are delegated to the pipeline process engine.

(require racket/list
         racket/string
         racket/port
         "../state.rkt"
         "../io.rkt"
         "../context.rkt"
         "../control.rkt"
         "../registry.rkt"
         "../jobs/table.rkt"
         "../syntax/ast.rkt"
         "../syntax/parser.rkt"
         "../syntax/pattern.rkt"
         "expand.rkt"
         "computation.rkt"
         "display.rkt"
         "pipeline.rkt")

(provide
 program->computation
 source->computation
 pipeline-ast->computation
 command-ast->computation
 comp->direct-command)

;; ── helpers ───────────────────────────────────────────────────────────

(define (finish-status ctx status)
  (values (sh-ctx-with-status ctx status) status))

(define (source->computation source)
  (program->computation (parse-shell source)))

(define (run-source-for-cmdsub source st top-io commands runtime)
  (define out (open-output-string))
  (define cap-io
    (io (io-read-fn top-io)
        (λ (v) (io-write-value! out v))
        (λ (v) (io-write-err top-io v))
        (λ () (io-flush top-io))
        (λ () (void))
        #f))
  (define comp (source->computation source))
  (define ctx (sh-ctx st cap-io runtime commands))
  (run-comp comp ctx)
  (regexp-replace #rx"[\r\n]+$" (get-output-string out) ""))

(define (call-with-cmdsub ctx thunk)
  (parameterize ([current-cmdsub-executor
                  (λ (source st)
                    (run-source-for-cmdsub
                     source st
                     (sh-ctx-io ctx)
                     (sh-ctx-commands ctx)
                     (sh-ctx-runtime ctx)))])
    (thunk)))

;; ── leaf pipeline execution ───────────────────────────────────────────

(define (leaf-pipeline-comp pl background? description)
  (make-comp
   (λ (ctx)
     (define st0 (sh-ctx-state ctx))
     (define io* (sh-ctx-io ctx))
     (define commands (sh-ctx-commands ctx))
     (define runtime (sh-ctx-runtime ctx))
     (parameterize ([current-shell-commands commands]
                    [current-shell-runtime runtime]
                    [current-source-executor
                     (λ (source state io)
                       (define cctx (sh-ctx state io runtime commands))
                       (define-values (ctx* status)
                         (run-comp (source->computation source) cctx))
                       (values (sh-ctx-state ctx*) status))])
       (call-with-cmdsub
        ctx
        (λ ()
          (define-values (st* status)
            (run-pipeline! pl st0 io* commands runtime background?))
          (finish-status (sh-ctx-with-state ctx st*) status)))))
   pl
   description))

(define (comp->direct-command comp name)
  (direct-command
   name
   '()
   (λ (args st io)
     (define ctx (sh-ctx st io
                         (current-shell-runtime)
                         (current-shell-commands)))
     (define-values (ctx* status) (run-comp comp ctx))
     (values (sh-ctx-state ctx*) status))
   #f
   '()))

;; ── control-flow computation ──────────────────────────────────────────

(define (run-loop-step comp ctx)
  (with-handlers
      ([shell-break?
        (λ (e)
          (define levels (shell-break-levels e))
          (define st* (shell-break-state e))
          (if (> levels 1)
              (raise-break! (sub1 levels) st*)
              (values (sh-ctx-with-state ctx st*) 0 'break)))]
       [shell-continue?
        (λ (e)
          (define levels (shell-continue-levels e))
          (define st* (shell-continue-state e))
          (if (> levels 1)
              (raise-continue! (sub1 levels) st*)
              (values (sh-ctx-with-state ctx st*) 0 'continue)))])
    (parameterize ([current-loop-depth (add1 (current-loop-depth))])
      (define-values (ctx* status) (run-comp comp ctx))
      (values ctx* status 'normal))))

(define (program->computation program)
  (define line-comps (map command-line->comp program))
  (make-comp
   (λ (ctx)
     (let loop ([cs line-comps]
                [ctx ctx]
                [status (shell-state-status (sh-ctx-state ctx))])
       (cond
         [(null? cs) (values ctx status)]
         [else
          (define-values (ctx* status*) (run-comp (car cs) ctx))
          (loop (cdr cs) ctx* status*)])))
   #f
   (string-join (map (λ (c) (or (comp-description c) "")) line-comps) "; ")))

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
                    [status (shell-state-status (sh-ctx-state ctx))])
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
       #f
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

;; Returns #f for plain simple/direct commands that the low-level pipeline
;; engine already executes directly, or a computation for compounds/control.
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

(define (wrap-comp comp redirs negated?)
  (define c (comp-with-redirs comp redirs))
  (if negated? (comp-negate c) c))

(define (lines->comp lines)
  (program->computation lines))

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
     #f "if ... fi"))
  (wrap-comp core (if-command-redirs cmd) (if-command-negated? cmd)))

(define (for-command->comp cmd)
  (define var (for-command-var cmd))
  (define words (for-command-words cmd))
  (define body-comp (lines->comp (for-command-body cmd)))
  (define core
    (make-comp
     (λ (ctx)
       (define st0 (sh-ctx-state ctx))
       (define iterable
         (if (eq? words 'default)
             (shell-state-args st0)
             (call-with-cmdsub
              ctx
              (λ ()
                (append-map (λ (wt) (expand-word-token/env wt st0)) words)))))
       (let loop ([rest iterable] [ctx ctx] [last-status 0])
         (cond
           [(null? rest) (finish-status ctx last-status)]
           [else
            (define st* (shell-state-set (sh-ctx-state ctx) var (car rest)))
            (define-values (ctx-body body-status flow)
              (run-loop-step body-comp (sh-ctx-with-state ctx st*)))
            (case flow
              [(break) (finish-status ctx-body 0)]
              [else (loop (cdr rest) ctx-body body-status)])])))
     #f "for ... done"))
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
     #f (format "~a ... done" kind)))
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
       (define st0 (sh-ctx-state ctx))
       (define matched
         (call-with-cmdsub
          ctx
          (λ ()
            (define subject
              (expand-word-token->string/env subject-wt st0))
            (for/first ([cl (in-list clauses)]
                        #:when (ormap
                                (λ (p)
                                  (glob-match?
                                   (expand-word-token->string/env p st0)
                                   subject))
                                (car cl)))
              cl))))
       (cond
         [(not matched) (finish-status ctx 0)]
         [(not (cdr matched)) (finish-status ctx 0)]
         [else (run-comp (cdr matched) ctx)]))
     #f "case ... esac"))
  (wrap-comp core (case-command-redirs cmd) (case-command-negated? cmd)))

(define (function-def->comp cmd)
  (define name (function-def-name cmd))
  (define body-comp (single-command->comp (function-def-body cmd)))
  (define proc
    (λ (argv ctx)
      (define caller-args (shell-state-args (sh-ctx-state ctx)))
      (define entry-st (shell-state-with-args (sh-ctx-state ctx) argv))
      (define-values (ctx* status)
        (parameterize ([current-return-depth (add1 (current-return-depth))])
          (with-handlers
              ([shell-return?
                (λ (e)
                  (values (sh-ctx-with-state ctx (shell-return-state e))
                          (shell-return-code e)))])
            (run-comp body-comp (sh-ctx-with-state ctx entry-st)))))
      (define st* (shell-state-with-args (sh-ctx-state ctx*) caller-args))
      (define st** (shell-state-with-status st* status))
      (values (sh-ctx-with-state ctx* st**) status)))
  (make-comp
   (λ (ctx)
     (define fn (shell-function name proc))
     (define st* (shell-state-set-function (sh-ctx-state ctx) name fn))
     (finish-status (sh-ctx-with-state ctx st*) 0))
   #f
   (format "~a()" name)))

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
