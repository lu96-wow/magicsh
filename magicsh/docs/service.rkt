#lang racket

;;; magicsh/docs/service.rkt - docs lookup executed inside the helper process
;;;
;;; Input is a typed docs-request (or a legacy request hash coerced by
;;; protocol.rkt).  Output is a validated docs-result value; protocol.rkt
;;; handles plain-data encoding across the helper boundary.
;;;
;;; Cache is a mutable hash owned by the helper process (never config-env/session state).

(require racket/list
         racket/string
         "model.rkt"
         "protocol.rkt"
         "text.rkt"
         "man.rkt"
         "racket-docs.rkt")

(provide docs-lookup)

(define (man-lines name page)
  (append
   (list name section-man-1)
   (string-split (man-page-content page) "\n" #:trim? #f)))

(define (racket-missing-lines name)
  (racket-missing-doc-lines name (racket-doc-diagnostic-lines)))

(define (docs-lookup req-in cache)
  (define req (coerce-docs-request 'docs-lookup req-in))
  (define id (docs-request-id req))
  (define service (docs-request-service req))
  (define name (docs-request-name req))
  (define query-name (docs-request-query-name req))
  (define target-kind (docs-request-target-kind req))
  (define source (docs-request-source req))
  (define modules (docs-request-modules req))
  (with-handlers
      ([exn? (λ (e)
               (make-docs-result id 'error name target-kind source
                                 (docs-lookup-failure-lines name (exn-message e))
                                 (hash 'service service)))])
    (case service
      [(man)
       (define page (man-page-result query-name #:section 1 #:cache cache))
       (if page
           (make-docs-result id 'ok name target-kind source
                             (man-lines name page)
                             (hash 'service 'man 'section 1))
           (make-docs-result id 'missing name target-kind source
                             (man-missing-lines name query-name)
                             (hash 'service 'man 'section 1)))]
      [(racket)
       (define d (docs-for query-name #:modules modules #:cache cache))
       (if d
           (make-docs-result id 'ok name target-kind source
                             (racket-doc->lines d)
                             (hash 'service 'racket 'modules modules))
           (make-docs-result id 'missing name target-kind source
                             (racket-missing-lines name)
                             (hash 'service 'racket 'modules modules)))]
      [else
       ;; make-docs-request validates known services; keep a defensive branch
       ;; for embedders that construct a request struct directly.
       (make-docs-result id 'error name target-kind source
                         (docs-unknown-service-lines name service)
                         (hash 'service service))])))
