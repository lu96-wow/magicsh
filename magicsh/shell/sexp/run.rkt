#lang racket

;;; magicsh - execute s-expression specs, capture output, and manage jobs

(require racket/list
         racket/string
         racket/file
         "../io.rkt"
         "../state.rkt"
         "../env.rkt"
         "../registry.rkt"
         "../jobs/table.rkt"
         "../jobs/operations.rkt"
         "../exec/program.rkt"
         "spec.rkt"
         "redirect.rkt"
         "lower.rkt"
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

(define (run-foreground-raw spec state io commands runtime)
  (define spec* (normalize-spec spec))
  (define before (job-id-set runtime))
  (define st0 (or state (initial-shell-state)))
  (define-values (st status)
    (shell-run-program st0 (spec->program spec*) io commands runtime))
  (define stopped (find-new-stopped-job runtime before))
  (values st status stopped))

(define (sh-run/i spec
                  #:state [state #f]
                  #:io [io #f]
                  #:commands [commands #f]
                  #:runtime [runtime #f])
  (define-values (rt io* cmds) (resolve-runtime-args runtime io commands))
  (define-values (st status stopped)
    (run-foreground-raw spec state io* cmds rt))
  ;; When using the ambient shell state (no explicit #:state), propagate cwd/env
  ;; changes back to the process environment shared with shell mode.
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
  (define-values (st status stopped)
    (run-foreground-raw spec state io* cmds rt))
  (unless state (sync-shell-state! st))
  (cond
    [(not stopped) (int->sh-status status)]
    [else
     ;; sh-run waits until exit even if the job is stopped: resume it until
     ;; it finishes (contrast sh-run/i which returns on stopped).
     (let loop ([j stopped])
       (define-values (code j*)
         (runtime-fg! rt j))
       (if j*
           (loop j*)
           (int->sh-status code)))]))

(define (sh-start spec
                  #:state [state #f]
                  #:io [io #f]
                  #:commands [commands #f]
                  #:runtime [runtime #f])
  (define-values (rt io* cmds) (resolve-runtime-args runtime io commands))
  (define spec* (normalize-spec spec))
  (define before (job-id-set rt))
  (define st0 (or state (initial-shell-state)))
  (define-values (_st status)
    (shell-run-program st0 (spec->background-program spec*) io* cmds rt))
  (define new-job
    (for/first ([j (in-list (runtime-jobs-list rt))]
                #:when (not (hash-has-key? before (job-id j))))
      j))
  (or new-job
      ;; builtin-only background runs inline; record a completed job so the
      ;; returned handle still has a stable id/status.
      (runtime-add-job! rt #f '() (spec->display spec*) 'done status)))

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
