#lang racket

;;; magicsh/docs/helper-main.rkt - standalone docs helper process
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
         "text.rkt"
         "service.rkt")

(define proto-in (current-input-port))
(define proto-out (current-output-port))
;; Keep stdout clean for the protocol: Racket/library prints go to stderr.
(current-output-port (current-error-port))

(define (error-result-for-request req-or-#f e)
  (if req-or-#f
      (make-docs-result (docs-request-id req-or-#f)
                        'error
                        (docs-request-name req-or-#f)
                        (docs-request-target-kind req-or-#f)
                        (docs-request-source req-or-#f)
                        (docs-helper-error-lines "docs" (exn-message e))
                        (hash 'service 'helper))
      (make-docs-result #f
                        'error
                        "docs"
                        'docs
                        'helper
                        (docs-helper-error-lines "docs" (exn-message e))
                        (hash 'service 'helper))))

(define (helper-loop cache)
  (define msg (read proto-in))
  (cond
    [(eof-object? msg) (void)]
    [(equal? msg '(docs-shutdown)) (void)]
    [(and (pair? msg) (eq? (car msg) 'docs-request))
     (define result
       (with-handlers
           ([exn? (λ (e)
                    (define req
                      (with-handlers ([exn? (λ (_) #f)])
                        (wire->docs-request msg)))
                    (error-result-for-request req e))])
         (define req (wire->docs-request msg))
         (docs-lookup req cache)))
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
