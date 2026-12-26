#lang racket

;;; magicsh/jobs/select.rkt - job selection, formatting, and pruning (read-mostly)

(require racket/list
         racket/string
         "table.rkt")

(provide
 job-state->label
 runtime-current-job-id runtime-select-job runtime-find-job-by-pid
 runtime-job-lines runtime-prune-done!)

(define (job-state->label state)
  (case state
    [(running) "Running"]
    [(stopped) "Stopped"]
    [(done) "Done"]
    [else (format "~a" state)]))

;; ── selection / formatting ────────────────────────────────────────────

(define (runtime-current-job-id jr)
  (define js (runtime-jobs-list jr))
  (define active (filter (λ (j) (not (eq? (job-state j) 'done))) js))
  (define pool (if (null? active) js active))
  (and (pair? pool) (job-id (last pool))))

(define (runtime-select-job jr spec)
  (define js (runtime-jobs-list jr))
  (define active (filter (λ (j) (not (eq? (job-state j) 'done))) js))
  (define current-id (runtime-current-job-id jr))
  (define (job-by-id id)
    (and id (runtime-job jr id)))
  (cond
    [(or (not spec) (string=? spec "%") (string=? spec "%%")
         (string=? spec "%+"))
     (job-by-id current-id)]
    [(string=? spec "%-")
     (define ids (map job-id (sort active > #:key job-id)))
     (and (>= (length ids) 2) (job-by-id (cadr ids)))]
    [(and (string? spec) (string-prefix? spec "%"))
     (define n (string->number (substring spec 1)))
     (and n (job-by-id n))]
    [(and (string? spec) (string->number spec))
     => (λ (n) (job-by-id (inexact->exact n)))]
    [(and (string? spec) (string-prefix? spec "pid:"))
     (define pid (string->number (substring spec 4)))
     (and pid
          (for/first ([j (in-list js)]
                      #:when (memv pid (job-pids j)))
            j))]
    [else #f]))

(define (runtime-find-job-by-pid jr pid)
  (for/first ([j (in-list (runtime-jobs-list jr))]
              #:when (memv pid (job-pids j)))
    j))

(define (runtime-job-leader-pid j)
  (or (job-pgid j)
      (and (pair? (job-pids j)) (car (job-pids j)))
      0))

(define (runtime-job-lines jr
                           #:jobs [selected-jobs #f]
                           #:long? [long? #f]
                           #:pids-only? [pids-only? #f])
  (define js (sort (or selected-jobs (runtime-jobs-list jr)) < #:key job-id))
  (define n (length js))
  (for/list ([j (in-list js)] [i (in-naturals)])
    (cond
      [pids-only?
       (format "~a" (runtime-job-leader-pid j))]
      [else
       (define marker
         (cond
           [(= i (sub1 n)) "+"]
           [(= i (- n 2)) "-"]
           [else " "]))
       (if long?
           (format "[~a] ~a ~a ~a    ~a"
                   (job-id j) marker (runtime-job-leader-pid j)
                   (job-state->label (job-state j)) (job-command j))
           (format "[~a] ~a ~a    ~a"
                   (job-id j) marker (job-state->label (job-state j))
                   (job-command j)))])))

(define (runtime-prune-done! jr)
  (for ([j (in-list (runtime-jobs-list jr))]
        #:when (eq? (job-state j) 'done))
    (runtime-remove-job! jr (job-id j)))
  (void))
