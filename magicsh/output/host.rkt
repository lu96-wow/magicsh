#lang racket

;;; magicsh/output/host.rkt
;;;
;;; Terminal output host for the pure UI renderer:
;;;   * display-host = write-ops! / flush! / query-cursor! capability bundle
;;;   * present-screen! diffs old/new screen -> frame ops -> output/sink -> term
;;;
;;; ANSI serialization remains exclusively in output/sink.rkt.

(require "../ui/render/frame.rkt"
         "sink.rkt")

(provide
 (struct-out display-host)
 make-display-host
 default-display-host
 present-screen!
 present-resize!
 clear-rows!
 clear-screen!)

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

(define (write-and-flush-ops! host ops)
  (unless (null? ops)
    ((display-host-write-ops! host) ops)
    ((display-host-flush! host)))
  (void))

;; Compute dirty-row ops between old/new screens and write/flush once.
(define (present-screen! host old-screen new-screen
                         [origin-row 0] [origin-col 0])
  (write-and-flush-ops!
   host (render-frame-ops old-screen new-screen origin-row origin-col)))

;; Resize-aware presentation: repaint all rows owned by either the old or
;; the new screen (including old rows that became empty) while leaving rows
;; empty in both untouched so terminal history/output is preserved.
(define (present-resize! host old-screen new-screen
                         [origin-row 0] [origin-col 0]
                         #:extra-clear-rows [extra-clear-rows '()])
  (write-and-flush-ops!
   host (render-resize-ops old-screen new-screen origin-row origin-col
                           #:extra-clear-rows extra-clear-rows)))

;; Clear specific rows and reposition the cursor (host exit cleanup).
(define (clear-rows! host rows target-row target-col
                     [origin-row 0] [origin-col 0])
  (write-and-flush-ops!
   host (clear-rows-ops rows target-row target-col origin-row origin-col)))

;; Clear every row owned by an old screen and reposition the cursor.
(define (clear-screen! host old-screen target-row target-col
                       [origin-row 0] [origin-col 0])
  (write-and-flush-ops!
   host (clear-screen-ops old-screen target-row target-col
                          origin-row origin-col)))
