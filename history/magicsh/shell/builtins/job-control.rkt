#lang racket

;;; magicsh - job-control builtin handlers (jobs/fg/bg/wait/kill)

(require racket/list
         racket/string
         "../io.rkt"
         "../state.rkt"
         "../signals.rkt"
         "../jobs/table.rkt"
         "../jobs/select.rkt"
         "../jobs/reap.rkt"
         "../jobs/operations.rkt"
         "../../os/linux/process.rkt"
         "../../os/linux/signal.rkt")

(provide
 builtin-jobs builtin-fg builtin-bg builtin-wait builtin-kill)

(define (builtin-jobs args st io)
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (for ([line (in-list (runtime-job-lines rt))])
    (io-write io (string-append line "\n")))
  (runtime-prune-done! rt)
  (values st 0))

(define (builtin-fg args st io)
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (define spec (if (null? args) #f (car args)))
  (define job (runtime-select-job rt spec))
  (cond
    [(not job)
     (io-write-err io "fg: no such job\n")
     (values st 1)]
    [(eq? (job-state job) 'done)
     (io-write-err io (format "fg: job ~a has finished\n" (job-id job)))
     (runtime-prune-done! rt)
     (values st 1)]
    [else
     (io-write io (format "[~a] ~a\n" (job-id job) (job-command job)))
     (define-values (status _j) (runtime-fg! rt job))
     (values st status)]))

(define (builtin-bg args st io)
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (define spec (if (null? args) #f (car args)))
  (define job (runtime-select-job rt spec))
  (cond
    [(not job)
     (io-write-err io "bg: no such job\n")
     (values st 1)]
    [(eq? (job-state job) 'done)
     (io-write-err io (format "bg: job ~a has finished\n" (job-id job)))
     (values st 1)]
    [else
     (define j*
       (with-handlers ([exn? (λ (e)
                               (io-write-err io (format "bg: ~a\n" (exn-message e)))
                               #f)])
         (runtime-bg! rt job)))
     (if j*
         (begin
           (io-write io (format "[~a] ~a &\n" (job-id j*) (job-command j*)))
           (values st 0))
         (values st 1))]))

(define (builtin-wait args st io)
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (cond
    [(null? args)
     (define jobs (runtime-jobs-list rt))
     (define status 0)
     (for ([j (in-list jobs)]
           #:when (eq? (job-state j) 'running))
       (define-values (s _) (runtime-wait-job! rt (job-id j)))
       (set! status s))
     (values st status)]
    [else
     (define status 0)
     (for ([spec (in-list args)])
       (define job (runtime-select-job rt spec))
       (cond
         [(not job)
          (io-write-err io (format "wait: no such job: ~a\n" spec))
          (set! status 127)]
         [else
          (define-values (s _) (runtime-wait-job! rt (job-id job)))
          (set! status s)]))
     (values st status)]))

(define (builtin-kill args st io)
  (define rt (current-shell-runtime))
  (reap-jobs! rt)
  (define-values (sig targets)
    (cond
      [(and (pair? args)
            (string-prefix? (car args) "-")
            (> (string-length (car args)) 1)
            (signal-number (substring (car args) 1)))
       => (λ (n) (values n (cdr args)))]
      [else (values SIGTERM args)]))
  (cond
    [(null? targets)
     (io-write-err io "kill: usage: kill [-SIGNAL] pid|%job ...\n")
     (values st 1)]
    [else
     (define ok? #t)
     (for ([target (in-list targets)])
       (cond
         [(string-prefix? target "%")
          (define job (runtime-select-job rt target))
          (if (not job)
              (begin
                (io-write-err io (format "kill: no such job: ~a\n" target))
                (set! ok? #f))
              (unless (runtime-signal-job! rt job sig)
                (io-write-err io (format "kill: failed for job ~a\n" target))
                (set! ok? #f)))]
         [else
          (define pid (string->number target))
          (cond
            [(not pid)
             (io-write-err io (format "kill: invalid target: ~a\n" target))
             (set! ok? #f)]
            [(not (send-signal! (inexact->exact pid) sig))
             (io-write-err io (format "kill: failed for pid ~a\n" target))
             (set! ok? #f)])]))
     (reap-jobs! rt)
     (values st (if ok? 0 1))]))
