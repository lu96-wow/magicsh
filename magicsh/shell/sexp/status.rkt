#lang racket

;;; magicsh - structured shell status values for the s-expression API

(require "../jobs/table.rkt")

(provide
 (struct-out sh-status)
 sh-status->exit-code
 sh-ok? sh-failed? sh-killed? sh-stopped? sh-running?
 int->sh-status job->sh-status)

(struct sh-status (kind value) #:transparent)

(define (sh-status->exit-code s)
  (case (sh-status-kind s)
    [(ok) 0]
    [(failed) (sh-status-value s)]
    [(killed stopped) (+ 128 (sh-status-value s))]
    [(running) 0]
    [else 1]))

(define (sh-ok? s) (eq? (sh-status-kind s) 'ok))
(define (sh-failed? s) (eq? (sh-status-kind s) 'failed))
(define (sh-killed? s) (eq? (sh-status-kind s) 'killed))
(define (sh-stopped? s) (eq? (sh-status-kind s) 'stopped))
(define (sh-running? s) (eq? (sh-status-kind s) 'running))

(define (int->sh-status code)
  (cond
    [(= code 0) (sh-status 'ok 0)]
    [(< code 128) (sh-status 'failed code)]
    [else (sh-status 'killed (- code 128))]))

(define (job->sh-status j)
  (case (job-state j)
    [(running) (sh-status 'running #f)]
    [(stopped)
     (define st (job-status j))
     (sh-status 'stopped (if (>= st 128) (- st 128) st))]
    [(done) (int->sh-status (job-status j))]
    [else (sh-status 'failed 1)]))
