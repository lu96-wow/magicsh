#lang racket

;;; magicsh/docs/protocol.rkt - typed request/result codec for docs helpers
;;;
;;; In-process docs requests use the typed `docs-request` struct and results
;;; use `docs-result`.  Crossing the helper-process pipe boundary encodes them
;;; as plain sexpr data:
;;;
;;;   request wire : (docs-request <hash>)
;;;   result wire  : (docs-result id status name kind source lines meta)
;;;
;;; `make-docs-request` / `make-docs-result` validate field types; decoders
;;; validate wire/list forms so malformed payloads fail clearly instead of
;;; leaking magic-key hash lookups into service/runtime code.

(require "model.rkt")

(provide
 ;; request value + constructors/accessors/validators
 docs-request?
 docs-request-id
 docs-request-service
 docs-request-name
 docs-request-query-name
 docs-request-target-kind
 docs-request-source
 docs-request-modules
 make-docs-request
 docs-request->hash
 hash->docs-request
 coerce-docs-request
 docs-request-wire
 wire->docs-request

 ;; result codec
 docs-result->list
 list->docs-result)

;; ── docs request ──────────────────────────────────────────────────────

(struct docs-request
  (id
   service       ; 'man | 'racket
   name
   query-name
   target-kind   ; symbol from docs/target.rkt
   source        ; 'shell | 'repl
   modules)      ; list of module paths/symbols
  #:transparent)

(define (check-request-fields who id service name query-name target-kind source modules)
  (unless (exact-integer? id)
    (error who "id must be an exact integer, got: ~s" id))
  (unless (memq service '(man racket))
    (error who "service must be 'man or 'racket, got: ~s" service))
  (unless (and (string? name) (positive? (string-length name)))
    (error who "name must be a non-empty string, got: ~s" name))
  (unless (and (string? query-name) (positive? (string-length query-name)))
    (error who "query-name must be a non-empty string, got: ~s" query-name))
  (unless (symbol? target-kind)
    (error who "target-kind must be a symbol, got: ~s" target-kind))
  (unless (symbol? source)
    (error who "source must be a symbol, got: ~s" source))
  (unless (list? modules)
    (error who "modules must be a list, got: ~s" modules))
  (void))

(define (make-docs-request #:id id
                           #:service service
                           #:name name
                           #:query-name [query-name name]
                           #:target-kind target-kind
                           #:source source
                           #:modules [modules '()])
  (check-request-fields 'make-docs-request id service name query-name
                        target-kind source modules)
  (docs-request id service name query-name target-kind source modules))

(define (docs-request->hash req)
  (unless (docs-request? req)
    (error 'docs-request->hash "expected docs-request, got: ~s" req))
  (hash 'id (docs-request-id req)
        'service (docs-request-service req)
        'name (docs-request-name req)
        'query-name (docs-request-query-name req)
        'target-kind (docs-request-target-kind req)
        'source (docs-request-source req)
        'modules (docs-request-modules req)))

(define (hash->docs-request h)
  (unless (hash? h)
    (error 'hash->docs-request "expected request hash, got: ~s" h))
  (define (required key)
    (unless (hash-has-key? h key)
      (error 'hash->docs-request "missing request field: ~s" key))
    (hash-ref h key))
  (define (optional key default)
    (if (hash-has-key? h key) (hash-ref h key) default))
  (define id (required 'id))
  (define service (required 'service))
  (define name (required 'name))
  (make-docs-request #:id id
                     #:service service
                     #:name name
                     #:query-name (optional 'query-name name)
                     #:target-kind (required 'target-kind)
                     #:source (required 'source)
                     #:modules (optional 'modules '())))

;; Accept a typed request, or a legacy plain hash from embedders/tests.
(define (coerce-docs-request who v)
  (cond
    [(docs-request? v) v]
    [(hash? v) (hash->docs-request v)]
    [else
     (error who "expected docs-request or request hash, got: ~s" v)]))

(define (docs-request-wire req)
  (list 'docs-request (docs-request->hash
                       (coerce-docs-request 'docs-request-wire req))))

(define (wire->docs-request msg)
  (unless (and (list? msg)
               (= (length msg) 2)
               (eq? (car msg) 'docs-request))
    (error 'wire->docs-request "invalid docs request message: ~s" msg))
  (hash->docs-request (cadr msg)))

;; ── docs result ───────────────────────────────────────────────────────

(define (docs-result->list r)
  (unless (docs-result? r)
    (error 'docs-result->list "expected docs-result, got: ~s" r))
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
  (apply make-docs-result (cdr x)))
