#lang racket

;;; magicsh - job records and mutable runtime job table

(require racket/list)

(provide
 (struct-out job) new-job
 (struct-out shell-runtime)
 make-shell-runtime current-shell-runtime
 runtime-jobs-list runtime-job runtime-put-job! runtime-remove-job!
 runtime-add-job!
 current-exit-job-hup?)

(struct job (id pgid pids command state status) #:transparent)

(define (new-job id pgid pids command state status)
  (job id pgid pids command state status))

(struct shell-runtime (jobs next-id) #:mutable)

(define current-shell-runtime (make-parameter (shell-runtime (hash) 1)))

(define (make-shell-runtime) (shell-runtime (hash) 1))

(define (runtime-jobs-list rt)
  (sort (hash-values (shell-runtime-jobs rt)) < #:key job-id))

(define (runtime-job rt id)
  (hash-ref (shell-runtime-jobs rt) id #f))

(define (runtime-put-job! rt job)
  (set-shell-runtime-jobs! rt
                           (hash-set (shell-runtime-jobs rt) (job-id job) job))
  job)

(define (runtime-remove-job! rt id)
  (set-shell-runtime-jobs! rt (hash-remove (shell-runtime-jobs rt) id))
  (void))

(define (runtime-add-job! rt pgid pids command state status)
  (define id (shell-runtime-next-id rt))
  (set-shell-runtime-next-id! rt (add1 id))
  (runtime-put-job! rt (new-job id pgid pids command state status)))

(define current-exit-job-hup? (make-parameter #t))

