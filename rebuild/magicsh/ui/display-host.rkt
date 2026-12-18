#lang racket

;;; rebuild/magicsh/ui/display-host.rkt
;;;
;;; Minimal host protocol for display effects.  The pure surface never writes
;;; terminal bytes; this adapter serializes op IR via render/sink and performs
;;; flush/cursor-query side effects.

(require racket/port
         "display-effect.rkt"
         "display-event.rkt"
         "frame.rkt"
         "op.rkt"
         "../render/sink.rkt")

(provide
 (struct-out display-host)
 make-display-host
 default-display-host
 interpret-display-effects
 present-screen!)

(struct display-host
  (write-ops!     ; (ops) -> void
   flush!         ; () -> void
   query-cursor!) ; () -> (values ok? row col)
  #:transparent)

(define (make-display-host write-ops! flush! query-cursor!)
  (unless (procedure? write-ops!)
    (error 'make-display-host "write-ops! must be a procedure"))
  (unless (procedure? flush!)
    (error 'make-display-host "flush! must be a procedure"))
  (unless (procedure? query-cursor!)
    (error 'make-display-host "query-cursor! must be a procedure"))
  (display-host write-ops! flush! query-cursor!))

(define (default-display-host [port (current-output-port)])
  (display-host
   (λ (ops) (write-ops! ops port))
   (λ () (flush-output port))
   (λ () (values #f 0 0))))

;; Interpret display effects in order.  write/flush/query-cursor are performed
;; through the host; query-cursor returns a synthetic cursor-result-event.
;; Command/exit/notice effects are returned for the caller's shell/session loop.
(define (interpret-display-effects host effects)
  (define events '())
  (define pending '())
  (for ([fx (in-list effects)])
    (cond
      [(write-ops-effect? fx)
       ((display-host-write-ops! host) (write-ops-effect-ops fx))]
      [(flush-effect? fx)
       ((display-host-flush! host))]
      [(query-cursor-effect? fx)
       (define-values (ok? row col) ((display-host-query-cursor! host)))
       (set! events (append events (list (cursor-result-event ok? row col))))]
      [else
       (set! pending (append pending (list fx)))]))
  (values events pending))

;; Compute dirty-row ops between old/new screens and write/flush once.
(define (present-screen! host old-screen new-screen
                         [origin-row 0] [origin-col 0])
  (define ops (render-frame-ops old-screen new-screen origin-row origin-col))
  (unless (null? ops)
    ((display-host-write-ops! host) ops)
    ((display-host-flush! host)))
  (void))
