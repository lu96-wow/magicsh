#lang racket

;;; magicsh - immutable buoy state and geometry updates

(require "../workspace.rkt"
         "../../editor/commands.rkt"
         "../../editor/state.rkt")

(provide
 (struct-out buoy) make-buoy
 buoy-rows buoy-cols buoy-row buoy-col
 buoy-prompt buoy-reserve buoy-height buoy-active? buoy-editor buoy-frame
 buoy-set-editor buoy-set-prompt buoy-set-reserve buoy-set-position
 buoy-resize buoy-reset-input
 buoy-workspace)

(struct buoy
  (rows cols row col prompt reserve height active editor frame)
  #:transparent)

(define (buoy-active? b) (and (buoy-active b) #t))

(define (make-buoy rows cols row col
                   [prompt "$ "]
                   [reserve 0]
                   [editor (default-editor)])
  (unless (and (exact-positive-integer? rows) (exact-positive-integer? cols))
    (error 'make-buoy "invalid terminal size"))
  (unless (and (exact-nonnegative-integer? reserve) (< reserve rows))
    (error 'make-buoy "invalid reserve: ~a" reserve))
  (define r (max 0 (min row (sub1 rows))))
  (define c (max 0 (min col (sub1 cols))))
  (buoy rows cols r c prompt reserve 0 #f editor #f))

(define (buoy-workspace b)
  (make-workspace (buoy-rows b) (buoy-cols b)
                  #:reserve (buoy-reserve b)))

(define (buoy-set-editor b st)
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt b) (buoy-reserve b) (buoy-height b)
        (buoy-active b) st (buoy-frame b)))

(define (buoy-set-prompt b s)
  (unless (string? s) (error 'buoy-set-prompt "prompt must be string"))
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        s (buoy-reserve b) (buoy-height b) (buoy-active b)
        (buoy-editor b) (buoy-frame b)))

(define (buoy-set-reserve b n)
  (unless (and (exact-nonnegative-integer? n) (< n (buoy-rows b)))
    (error 'buoy-set-reserve "invalid reserve: ~a" n))
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt b) n (buoy-height b) (buoy-active b)
        (buoy-editor b) (buoy-frame b)))

(define (buoy-set-position b row col)
  (buoy (buoy-rows b) (buoy-cols b)
        (max 0 (min row (sub1 (buoy-rows b))))
        (max 0 (min col (sub1 (buoy-cols b))))
        (buoy-prompt b) (buoy-reserve b) 0
        (buoy-active b) (buoy-editor b) (buoy-frame b)))

(define (buoy-reset-input b)
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt b) (buoy-reserve b) (buoy-height b)
        #t (editor-reset-empty (buoy-editor b)) (buoy-frame b)))

(define (buoy-resize b rows cols)
  (unless (and (exact-positive-integer? rows) (exact-positive-integer? cols))
    (error 'buoy-resize "invalid terminal size"))
  (define reserve (min (buoy-reserve b) (sub1 rows)))
  (buoy rows cols
        (max 0 (min (buoy-row b) (sub1 rows)))
        (max 0 (min (buoy-col b) (sub1 cols)))
        (buoy-prompt b) reserve (buoy-height b) (buoy-active b)
        (buoy-editor b) #f))

