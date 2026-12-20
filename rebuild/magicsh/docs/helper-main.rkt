#lang racket

;;; rebuild/magicsh/docs/helper-main.rkt - standalone docs helper process
;;;
;;; Runs as a real OS process spawned by app/docs-runtime.rkt.  It reads plain
;;; sexpr requests from stdin and writes plain sexpr replies to stdout:
;;;
;;;   request : (docs-request <hash>)
;;;   reply   : (docs-result id status name kind source lines meta)
;;;   stop    : (docs-shutdown)
;;;
;;; All accidental stdout output from libraries is redirected to stderr after
;;; saving the protocol port; stderr itself is /dev/null in the helper spawn.

(require racket/port
         "model.rkt"
         "protocol.rkt"
         "service.rkt")

(define proto-in (current-input-port))
(define proto-out (current-output-port))
;; Keep stdout clean for the protocol: Racket/library prints go to stderr.
(current-output-port (current-error-port))

(define (handle-request req cache)
  (with-handlers
      ([exn? (λ (e)
               (docs-result (hash-ref req 'id #f)
                            'error
                            (let ([n (hash-ref req 'name "docs")])
                              (if (string? n) n "docs"))
                            (hash-ref req 'target-kind 'docs)
                            (hash-ref req 'source 'shell)
                            (list "docs" "── 文档 ──"
                                  (format "docs helper 错误：~a" (exn-message e)))
                            (hash)))])
    (docs-lookup req cache)))

(define (helper-loop cache)
  (define msg (read proto-in))
  (cond
    [(eof-object? msg) (void)]
    [(equal? msg '(docs-shutdown)) (void)]
    [(and (pair? msg) (eq? (car msg) 'docs-request))
     (define req (cadr msg))
     (define result (handle-request req cache))
     (write (docs-result->list result) proto-out)
     (newline proto-out)
     (flush-output proto-out)
     (helper-loop cache)]
    [(and (pair? msg) (eq? (car msg) 'docs-ping))
     (write '(docs-pong) proto-out)
     (newline proto-out)
     (flush-output proto-out)
     (helper-loop cache)]
    [else (helper-loop cache)]))

(helper-loop (make-hash))
