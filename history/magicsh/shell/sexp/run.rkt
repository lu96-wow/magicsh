#lang racket

;;; magicsh - execute first-class shell computations, capture output, jobs

(require racket/list
         racket/string
         racket/file
         "../io.rkt"
         "../state.rkt"
         "../env.rkt"
         "../context.rkt"
         "../registry.rkt"
         "../jobs/table.rkt"
         "../jobs/operations.rkt"
         "../exec/computation.rkt"
         "../exec/transform.rkt"
         "../syntax/ast.rkt"
         "forms.rkt"
         "redirect.rkt"
         "status.rkt")

(provide
 sh-run/bytevector sh-run/string
 sh-run sh-run/i sh-start)

(define (default-api-io)
  (io-ports (current-input-port)
            (current-output-port)
            (current-error-port)
            #f))

(define (resolve-runtime-args runtime io commands)
  (values (or runtime (current-shell-runtime))
          (or io (default-api-io))
          (or commands (current-shell-commands))))

(define (job-id-set rt)
  (for/hash ([j (in-list (runtime-jobs-list rt))]) (values (job-id j) #t)))

(define (find-new-stopped-job rt before)
  (for/first ([j (in-list (runtime-jobs-list rt))]
              #:when (and (eq? (job-state j) 'stopped)
                          (not (hash-has-key? before (job-id j)))))
    j))

(define (run-foreground-raw comp state io commands runtime)
  (define before (job-id-set runtime))
  (define st0 (or state (initial-shell-state)))
  (define ctx (sh-ctx st0 io runtime commands))
  (define-values (ctx* status) (run-comp comp ctx))
  (define st* (sh-ctx-state ctx*))
  (define stopped (find-new-stopped-job runtime before))
  (values st* status stopped))

(define (sh-run/i spec
                  #:state [state #f]
                  #:io [io #f]
                  #:commands [commands #f]
                  #:runtime [runtime #f])
  (define-values (rt io* cmds) (resolve-runtime-args runtime io commands))
  (define comp (normalize-spec spec))
  (define-values (st status stopped)
    (run-foreground-raw comp state io* cmds rt))
  (unless state (sync-shell-state! st))
  (if stopped
      (job->sh-status stopped)
      (int->sh-status status)))

(define (sh-run spec
                #:state [state #f]
                #:io [io #f]
                #:commands [commands #f]
                #:runtime [runtime #f])
  (define-values (rt io* cmds) (resolve-runtime-args runtime io commands))
  (define comp (normalize-spec spec))
  (define-values (st status stopped)
    (run-foreground-raw comp state io* cmds rt))
  (unless state (sync-shell-state! st))
  (cond
    [(not stopped) (int->sh-status status)]
    [else
     (let loop ([j stopped])
       (define-values (code j*)
         (runtime-fg! rt j))
       (if j*
           (loop j*)
           (int->sh-status code)))]))

(define (comp-background-computation comp)
  (define ast (comp->ast comp))
  (define pl
    (cond
      [(pipeline? ast) ast]
      [(or (simple-command? ast) (direct-command? ast))
       (pipeline (list ast) '())]
      [(not ast)
       (error 'sh-start
              "sh-start requires a command/pipeline computation with an AST body")]
      [else (error 'sh-start "unsupported background computation")]))
  (pipeline-ast->computation pl #t))

(define (sh-start spec
                  #:state [state #f]
                  #:io [io #f]
                  #:commands [commands #f]
                  #:runtime [runtime #f])
  (define-values (rt io* cmds) (resolve-runtime-args runtime io commands))
  (define comp (normalize-spec spec))
  (define bg-comp (comp-background-computation comp))
  (define before (job-id-set rt))
  (define st0 (or state (initial-shell-state)))
  (define ctx (sh-ctx st0 io* rt cmds))
  (define-values (_ctx status) (run-comp bg-comp ctx))
  (define new-job
    (for/first ([j (in-list (runtime-jobs-list rt))]
                #:when (not (hash-has-key? before (job-id j))))
      j))
  (or new-job
      (runtime-add-job! rt #f '() (comp-display comp) 'done status)))

;; ── captured-output helpers ───────────────────────────────────────────

(define (sh-run/bytevector spec
                           #:state [state #f]
                           #:commands [commands #f]
                           #:runtime [runtime #f])
  (define tmp (path->string (make-temporary-file "magicsh-capture-~a")))
  (dynamic-wind
    void
    (λ ()
      (define redirected (sh-redirect spec 1 'out tmp))
      (sh-run redirected #:state state #:commands commands #:runtime runtime)
      (file->bytes tmp))
    (λ ()
      (with-handlers ([exn? void]) (delete-file tmp)))))

(define (sh-run/string spec
                       #:state [state #f]
                       #:commands [commands #f]
                       #:runtime [runtime #f])
  (bytes->string/utf-8
   (sh-run/bytevector spec #:state state #:commands commands #:runtime runtime)
   #\uFFFD))
