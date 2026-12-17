#lang racket

;;; magicsh - job-control wrappers for the s-expression API

(require racket/list
         racket/string
         "../signals.rkt"
         "../jobs/table.rkt"
         "../jobs/select.rkt"
         "../jobs/reap.rkt"
         "../jobs/operations.rkt"
         "status.rkt")

(provide
 sh-job sh-job-status sh-jobs
 sh-job-id sh-job-pgid sh-job-pid
 sh-bg sh-fg sh-wait sh-kill)

(define (sh-job job-or-id
                #:runtime [runtime #f])
  (define rt (or runtime (current-shell-runtime)))
  (cond
    [(job? job-or-id)
     (runtime-job rt (job-id job-or-id))]
    [(exact-integer? job-or-id)
     (runtime-job rt job-or-id)]
    [(string? job-or-id)
     (runtime-select-job rt job-or-id)]
    [else #f]))

(define (resolve-job who job-or-id runtime)
  (define rt (or runtime (current-shell-runtime)))
  (define j (sh-job job-or-id #:runtime rt))
  (unless j
    (error who "no such job: ~a" job-or-id))
  (values j rt))

(define (sh-job-status job-or-id #:runtime [runtime #f])
  (define rt (or runtime (current-shell-runtime)))
  (reap-jobs! rt)
  (define j (sh-job job-or-id #:runtime rt))
  (and j (job->sh-status j)))

(define (sh-jobs #:runtime [runtime #f])
  (define rt (or runtime (current-shell-runtime)))
  (reap-jobs! rt)
  (runtime-jobs-list rt))

(define (sh-job-id job-or-id #:runtime [runtime #f])
  (define j (sh-job job-or-id #:runtime runtime))
  (and j (job-id j)))

(define (sh-job-pgid job-or-id #:runtime [runtime #f])
  (define j (sh-job job-or-id #:runtime runtime))
  (and j (job-pgid j)))

(define (sh-job-pid job-or-id #:runtime [runtime #f])
  (define j (sh-job job-or-id #:runtime runtime))
  (and j (and (pair? (job-pids j)) (car (job-pids j)))))

(define (sh-bg job-or-id #:runtime [runtime #f])
  (define-values (j rt) (resolve-job 'sh-bg job-or-id runtime))
  (reap-jobs! rt)
  (define j* (runtime-bg! rt j))
  (job->sh-status j*))

(define (sh-fg job-or-id #:runtime [runtime #f])
  (define-values (j rt) (resolve-job 'sh-fg job-or-id runtime))
  (reap-jobs! rt)
  (define-values (code j*)
    (runtime-fg! rt j))
  (if j*
      (job->sh-status j*)
      (int->sh-status code)))

(define (sh-wait job-or-id #:runtime [runtime #f])
  (define-values (j0 rt) (resolve-job 'sh-wait job-or-id runtime))
  (let loop ([j j0])
    (reap-jobs! rt)
    (define j1 (runtime-job rt (job-id j)))
    (cond
      [(not j1)
       (define-values (code _) (runtime-wait-job! rt (job-id j)))
       (int->sh-status code)]
      [(eq? (job-state j1) 'done)
       (define s (job->sh-status j1))
       (runtime-remove-job! rt (job-id j1))
       s]
      [else
       ;; resume/wait in foreground until it exits (if stopped, continue it)
       (define-values (code j*)
         (runtime-fg! rt j1))
       (if j*
           (loop j*)
           (int->sh-status code))])))

(define (sh-kill job-or-id signal #:runtime [runtime #f])
  (define-values (j rt) (resolve-job 'sh-kill job-or-id runtime))
  (reap-jobs! rt)
  (define sig (or (signal-number signal)
                  (error 'sh-kill "unknown signal: ~a" signal)))
  (unless (runtime-signal-job! rt j sig)
    (error 'sh-kill "failed to signal job ~a" (job-id j)))
  ;; Nonblocking reap only: signal delivery is asynchronous, callers that need
  ;; the final state can poll sh-job-status or wait for SIGCHLD.
  (reap-jobs! rt)
  (define j* (runtime-job rt (job-id j)))
  (if j*
      (job->sh-status j*)
      (sh-status 'ok 0)))
