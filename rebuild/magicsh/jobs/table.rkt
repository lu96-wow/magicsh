#lang racket

;;; rebuild/magicsh/jobs/table.rkt
;;;
;;; Job records and job-runtime table.  The mutable job-runtime value lives in
;;; runtime-env.extra (not in config-env snapshots) and is preserved across
;;; run-source calls.

(require racket/list
         "../env/runtime.rkt")

(provide
 (struct-out job) new-job
 (struct-out job-runtime)
 make-job-runtime
 runtime-jobs-list runtime-job runtime-put-job! runtime-remove-job!
 runtime-add-job!
 job-runtime-extra-key
 runtime-env-job-runtime
 runtime-env-ensure-job-runtime)

(struct job (id pgid pids command state status) #:transparent)

(define (new-job id pgid pids command state status)
  (job id pgid pids command state status))

(struct job-runtime (jobs next-id) #:mutable)

(define (make-job-runtime) (job-runtime (hash) 1))

(define job-runtime-extra-key 'magicsh-job-runtime)

(define (runtime-env-job-runtime rt)
  (hash-ref (runtime-env-extra rt) job-runtime-extra-key #f))

;; Returns (values job-runtime runtime-env'); reuses the existing object when
;; attached, so later mutable updates are visible through all ctx copies.
(define (runtime-env-ensure-job-runtime rt)
  (define existing (runtime-env-job-runtime rt))
  (if existing
      (values existing rt)
      (let ([jr (make-job-runtime)])
        (values jr (runtime-env-with-extra rt job-runtime-extra-key jr)))))

(define (runtime-jobs-list jr)
  (sort (hash-values (job-runtime-jobs jr)) < #:key job-id))

(define (runtime-job jr id)
  (hash-ref (job-runtime-jobs jr) id #f))

(define (runtime-put-job! jr job)
  (set-job-runtime-jobs! jr
                         (hash-set (job-runtime-jobs jr) (job-id job) job))
  job)

(define (runtime-remove-job! jr id)
  (set-job-runtime-jobs! jr (hash-remove (job-runtime-jobs jr) id))
  (void))

(define (runtime-add-job! jr pgid pids command state status)
  (define id (job-runtime-next-id jr))
  (set-job-runtime-next-id! jr (add1 id))
  (runtime-put-job! jr (new-job id pgid pids command state status)))
