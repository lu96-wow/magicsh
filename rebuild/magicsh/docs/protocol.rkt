#lang racket

;;; rebuild/magicsh/docs/protocol.rkt - plain-data boundary codec for docs helper processes
;;;
;;; Requests and results crossing the helper-process pipe boundary are ordinary
;;; lists, symbols, strings and hashes.  docs-result structs stay in the UI
;;; process.

(require "model.rkt")

(provide
 docs-result->list
 list->docs-result)

(define (docs-result->list r)
  (list 'docs-result
        (docs-result-id r)
        (docs-result-status r)
        (docs-result-name r)
        (docs-result-kind r)
        (docs-result-source r)
        (docs-result-lines r)
        (docs-result-meta r)))

(define (list->docs-result x)
  (unless (and (list? x) (= (length x) 8) (eq? (car x) 'docs-result))
    (error 'list->docs-result "invalid docs result: ~s" x))
  (define id (list-ref x 1))
  (define status (list-ref x 2))
  (define name (list-ref x 3))
  (define kind (list-ref x 4))
  (define source (list-ref x 5))
  (define lines (list-ref x 6))
  (define meta (list-ref x 7))
  (unless (and (memq status '(ok missing error))
               (string? name)
               (list? lines)
               (andmap string? lines)
               (hash? meta))
    (error 'list->docs-result "malformed docs result fields: ~s" x))
  (docs-result id status name kind source lines meta))
