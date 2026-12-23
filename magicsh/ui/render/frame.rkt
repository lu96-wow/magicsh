#lang racket

;;; magicsh/ui/render/frame.rkt - line-based frame refresh (screen -> row patches -> semantic ops)
;;;
;;; Responsibility:
;;;   * compare old/new input-time screen frames row by row
;;;   * emit ops only for dirty rows (line is the refresh unit)
;;;   * write each dirty row within its owned rectangle (never erase outside)
;;;   * handle scroll-out shift and cursor positioning
;;;   * no terminal IO: ops go to output/sink at the outer runner

(require racket/list
         "geometry.rkt"
         "op.rkt")

(provide
 screen-shift-up
 screen-diff-rows
 screen-resize-rows
 row->ops
 render-frame-ops
 render-resize-ops
 render-screen-ops
 clear-rows-ops
 clear-screen-ops)

(define (screen-shift-up s k)
  (define h (screen-height s))
  (define rows (screen-rows s))
  (define k* (max 0 (min k h)))
  (define nrows
    (for/vector ([r (in-range h)])
      (if (< (+ r k*) h)
          (vector-ref rows (+ r k*))
          '())))
  (make-screen (screen-width s) h nrows '() '()))

(define (screen-diff-rows old new)
  (define h (screen-height new))
  (cond
    [(not old)
     (for/list ([r (in-range h)]
                #:when (not (empty-row? (screen-row new r))))
       r)]
    [else
     (define oh (screen-height old))
     (for/list ([r (in-range h)]
                #:when
                (let ([o (if (< r oh) (screen-row old r) '())]
                      [n (screen-row new r)])
                  (and (not (equal? o n))
                       (or (not (empty-row? o))
                           (not (empty-row? n))))))
       r)]))

;; Rows that belong to the UI before or after a resize.  Rows empty in both
;; screens within the old viewport are deliberately untouched so main-screen
;; command output/history is preserved; rows that held an old window (now
;; empty) are rewritten as blanks, rows that gained a new window are painted,
;; and rows newly exposed by growing the terminal are always cleared.
(define (screen-resize-rows old new)
  (define h (screen-height new))
  (define oh (screen-height old))
  (for/list ([r (in-range h)]
             #:when
             (or (>= r oh)
                 (let ([o (screen-row old r)])
                   (or (not (empty-row? o))
                       (not (empty-row? (screen-row new r)))))))
    r))

(define (pad-op n)
  (if (<= n 0) '() (list (op-text (make-string n #\space)))))

(define (row->ops row-index new-row origin-row origin-col width)
  (define runs (sort new-row < #:key run-column))
  (define body
    (let loop ([runs runs] [col 0] [acc '()])
      (cond
        [(or (null? runs) (>= col width))
         ;; Never write trailing blank cells as spaces: terminals reflow stored
         ;; spaces when the window narrows, turning old full-width blank rows
         ;; into extra visual blank lines in scrollback history.
         (if (< col width)
             (append acc (list (op-clear-eol)))
             acc)]
        [else
         (define r (car runs))
         (define rc (run-column r))
         (define gap (pad-op (- rc col)))
         (define text (run-text r))
         (define face (run-face r))
         (define txt-op (if face (op-styled-text text face) (op-text text)))
         (define next-col (+ rc (run-length r)))
         (loop (cdr runs) (min width next-col)
               (append acc gap (list txt-op)))])))
  (append
   (list (op-move (+ origin-row row-index) origin-col))
   body))

(define (cursor-op old new origin-row origin-col)
  (define old-c (and old (screen-primary-cursor old)))
  (define c (screen-primary-cursor new))
  (define visibility
    (cond
      [(and c (not old-c)) (list (op-cursor-show))]
      [(and (not c) old-c) (list (op-cursor-hide))]
      [else '()]))
  (append
   visibility
   (if (not c)
       '()
       (let ([r (max 0 (min (cursor-row c) (sub1 (screen-height new))))]
             [col (max 0 (min (cursor-column c) (sub1 (screen-width new))))])
         (list (op-move (+ origin-row r) (+ origin-col col)))))))

(define (render-frame-ops old new origin-row origin-col)
  (cond
    [(and old
          (or (not (= (screen-width old) (screen-width new)))
              (not (= (screen-height old) (screen-height new)))))
     (render-resize-ops old new origin-row origin-col)]
    [else
     (define width (screen-width new))
     (define rows (screen-diff-rows old new))
     (append
      (append* (for/list ([r (in-list rows)])
                 (row->ops r (screen-row new r) origin-row origin-col width)))
      (cursor-op old new origin-row origin-col))]))

(define (render-resize-ops old new origin-row origin-col
                           #:extra-clear-rows [extra-clear-rows '()])
  (define width (screen-width new))
  (define old-width (screen-width old))
  (define h (screen-height new))
  (define old-h (screen-height old))
  (define full-rows
    (sort (filter (λ (r) (and (>= r 0) (< r h)))
                  (remove-duplicates
                   (append (screen-resize-rows old new) extra-clear-rows)))
          <))
  ;; When columns grow, untouched gap rows can still hold stale content in the
  ;; newly exposed right strip; erase it to EOL without writing spacer cells
  ;; that would later reflow as blank history lines when the window narrows.
  (define strip-ops
    (if (> width old-width)
        (append*
         (for/list ([r (in-range (min old-h h))]
                    #:unless (memv r full-rows))
           (list (op-move (+ origin-row r) (+ origin-col old-width))
                 (op-clear-eol))))
        '()))
  (append
   (append* (for/list ([r (in-list full-rows)])
              (row->ops r (screen-row new r) origin-row origin-col width)))
   strip-ops
   (cursor-op old new origin-row origin-col)))

(define (render-screen-ops screen origin-row origin-col)
  (render-frame-ops #f screen origin-row origin-col))

;; Clear specific physical rows and leave the cursor visible at the target.
;; Used by the host on exit to remove transient bottom windows without wiping
;; command output/history that was never owned by the UI screen model.
(define (clear-rows-ops rows target-row target-col
                        [origin-row 0] [origin-col 0])
  (define sorted (sort (remove-duplicates rows) <))
  (append
   (append* (for/list ([r (in-list sorted)])
              (list (op-move (+ origin-row r) origin-col)
                    (op-clear-line))))
   (list (op-cursor-show)
         (op-move (+ origin-row target-row) (+ origin-col target-col)))))

;; Clear every row that was non-empty in the presented screen model.
(define (clear-screen-ops screen target-row target-col
                           [origin-row 0] [origin-col 0])
  (define rows
    (for/list ([r (in-range (screen-height screen))]
               #:when (not (empty-row? (screen-row screen r))))
      r))
  (clear-rows-ops rows target-row target-col origin-row origin-col))
