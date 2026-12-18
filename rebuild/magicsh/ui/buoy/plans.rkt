#lang racket

;;; magicsh - pure buoy layout, render, notice, commit, and reclaim plans

(require racket/list
         (only-in tui/base-char/screen/width char-width)
         "../op.rkt"
         "../styled.rkt"
         "../geometry.rkt"
         "../viewport.rkt"
         "../panel.rkt"
         "../frame.rkt"
         "state.rkt"
         "view.rkt")

(provide
 buoy-layout
 buoy-render-plan buoy-render-with-panels
 buoy-notice-plan
 buoy-commit-plan buoy-reclaim-plan)

;; ── pure layout / render / commit / reclaim plans ─────────────────────

(define (buoy-layout b)
  (define-values (lines width all cr-row cr-col) (buoy-input-model b))
  (define rows
    (for/list ([vr (in-list all)])
      (runs->plain (project-vrow lines vr width))))
  (values rows cr-row cr-col))

;; Compose optional panels at absolute coordinates within the buoy screen.
(define (buoy-render-with-panels b panels)
  (define rows (buoy-rows b))
  (define cols (buoy-cols b))
  (define reserve (buoy-reserve b))
  (define col0 (buoy-col b))
  (define width (- cols col0))
  (define maxrows (- rows reserve))
  (unless (and (>= width 1) (>= maxrows 1))
    (error 'buoy-render-plan "invalid live rectangle"))
  (define-values (lines _width all cursor-abs-row cur-c-col)
    (buoy-input-model b))
  (define total (length all))
  (define drop (max 0 (- total maxrows)))
  (define visible (if (> drop 0) (list-tail all drop) all))
  (define h (length visible))
  (define cur-r (min (max 0 (- cursor-abs-row drop)) (sub1 h)))
  (define old-row (buoy-row b))
  (define old-height (buoy-height b))
  (define avail (- rows reserve old-row))
  (define overflow (max 0 (- h avail)))
  (define new-row (max 0 (- old-row overflow)))
  (define k (- old-row new-row))
  ;; Build screen rows: owned rectangle width x full usable height.
  (define screen-rows
    (let ([v (make-vector rows '())])
      (for ([j (in-range h)])
        (define r (+ new-row j))
        (when (< r rows)
          (define vr (list-ref visible j))
          (vector-set! v r (project-vrow lines vr width))))
      v))
  (define cursor-local-row (min (+ new-row cur-r) (sub1 rows)))
  (define cursor-run (cursor cursor-local-row cur-c-col #t))
  (define base-screen
    (make-screen width rows screen-rows
                 (list cursor-run)
                 '()))
  (define new-screen
    (if (null? panels)
        base-screen
        (compose-panels base-screen panels)))
  (define old-frame (buoy-frame b))
  (define scroll-ops
    (if (> k 0)
        (list (op-scroll-region 0 (sub1 rows))
              (op-scroll-up k)
              (op-scroll-region-reset))
        '()))
  (define old-for-diff
    (if (and old-frame (> k 0))
        (screen-shift-up old-frame k)
        old-frame))
  (define frame-ops
    (render-frame-ops old-for-diff new-screen 0 col0))
  (define ops (append scroll-ops frame-ops))
  (define b*
    (buoy rows cols new-row col0 (buoy-prompt-line b) reserve h #t
          (buoy-editor b) new-screen (buoy-input-mode b) (buoy-input-mode-locked? b)))
  (values ops b*))

(define (buoy-render-plan b)
  (buoy-render-with-panels b '()))

(define (truncate-display string width)
  (let loop ([i 0] [w 0] [acc '()])
    (cond
      [(>= i (string-length string)) (list->string (reverse acc))]
      [else
       (define ch (string-ref string i))
       (define cw (char-width ch))
       (if (<= (+ w cw) width)
           (loop (add1 i) (+ w cw) (cons ch acc))
           (list->string (reverse acc)))])))

;; Print notification lines at the current live-input position, clear the old
;; live rows, then leave the cursor at the start row for a fresh prompt/input
;; render. Editor content is preserved. Used for asynchronous job notices.
(define (buoy-notice-plan b lines)
  (define rows (buoy-rows b))
  (define cols (buoy-cols b))
  (define reserve (buoy-reserve b))
  (define col0 (buoy-col b))
  (define width (- cols col0))
  (define visible-last (- rows reserve 1))
  (define old-row (buoy-row b))
  (define old-height (buoy-height b))
  (define clear-ops
    (append*
     (for/list ([j (in-range old-height)]
                #:when (< (+ old-row j) rows))
       (list (op-move (+ old-row j) col0)
             (op-clear-eol)))))
  (define-values (notice-ops prompt-row)
    (if (null? lines)
        (values '() (min old-row visible-last))
        (let loop ([ls lines] [cur (min old-row visible-last)] [acc '()])
          (if (null? ls)
              (values acc cur)
              (let* ([line (truncate-display (car ls) width)]
                     [write-ops (list (op-move cur col0)
                                      (op-text line)
                                      (op-clear-eol))]
                     [last? (= cur visible-last)]
                     [advance-ops
                      (if last?
                          (if (= reserve 0)
                              (list (op-newline))
                              (list (op-scroll-region 0 visible-last)
                                    (op-move visible-last 0)
                                    (op-newline)
                                    (op-scroll-region-reset)
                                    (op-move visible-last 0)))
                          (list (op-newline)))]
                     [cur* (if last? visible-last (add1 cur))])
                (loop (cdr ls) cur* (append acc write-ops advance-ops)))))))
  (define b*
    (buoy rows cols prompt-row col0
          (buoy-prompt-line b) reserve 0 #t (buoy-editor b) #f
          (buoy-input-mode b) (buoy-input-mode-locked? b)))
  (values (append clear-ops notice-ops) b*))

(define (buoy-commit-plan b)
  (define rows (buoy-rows b))
  (define reserve (buoy-reserve b))
  (define visible-last (- rows reserve 1))
  (define buoy-row* (min (buoy-row b) (sub1 rows)))
  (define h (max 1 (buoy-height b)))
  (define last-row (min (+ buoy-row* (sub1 h)) visible-last))
  (define-values (ops new-row)
    (cond
      [(= last-row visible-last)
       (if (= reserve 0)
           (values (list (op-move last-row 0)
                         (op-newline))
                   visible-last)
           (values (list (op-scroll-region 0 visible-last)
                         (op-move visible-last 0)
                         (op-newline)
                         (op-scroll-region-reset)
                         (op-move visible-last 0))
                   visible-last))]
      [else
       (values (list (op-move last-row 0)
                     (op-newline))
               (add1 last-row))]))
  (define b*
    (buoy rows (buoy-cols b) new-row 0
          (buoy-prompt-line b) reserve 0 #f (buoy-editor b) #f
          (buoy-input-mode b) (buoy-input-mode-locked? b)))
  (values ops b*))

(define (buoy-reclaim-plan b cursor-row cursor-col)
  (define rows (buoy-rows b))
  (define reserve (buoy-reserve b))
  (define visible-last (- rows reserve 1))
  (define r (max 0 (min cursor-row (sub1 rows))))
  (define c (max 0 cursor-col))
  (define need-nl (> c 0))
  (define-values (ops new-row)
    (cond
      [(not need-nl)
       (values '() (min r visible-last))]
      [(and (> reserve 0) (>= r visible-last))
       (values (list (op-scroll-region 0 visible-last)
                     (op-move visible-last 0)
                     (op-newline)
                     (op-scroll-region-reset)
                     (op-move visible-last 0))
               visible-last)]
      [else
       (values (list (op-newline))
               (if (= r (sub1 rows)) (sub1 rows) (add1 r)))]))
  (define b*
    (buoy rows (buoy-cols b) new-row 0
          (buoy-prompt-line b) reserve 0 #t (buoy-editor b) #f
          (buoy-input-mode b) (buoy-input-mode-locked? b)))
  (values ops b*))

