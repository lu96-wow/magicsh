#lang racket

;;; magicsh - buoy input model: editor/sexp styled lines -> virtual rows

(require racket/list
         racket/string
         (only-in tui/base-char/screen/width char-width)
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../../editor/sexp-scan.rkt"
         "../styled.rkt"
         "../geometry.rkt"
         "../viewport.rkt"
         "../sexp-theme.rkt"
         "state.rkt")

(provide buoy-input-model runs->plain)

(define (buoy-styled-lines b)
  (define ed (buoy-editor b))
  (define doc (editor-document ed))
  (define lines (document-lines doc))
  (define prompt (buoy-prompt b))
  (define text (document->string doc))
  (define mode (input-mode-of-text text))
  (if (eq? mode 'sexp)
      (let* ([scan (scan-sexp-text text)]
             [sel (selection-point (editor-primary ed))]
             [cursor (cons (point-line sel) (point-column sel))]
             [face-lines (sexp-scan->face-lines scan cursor)]
             [styled
              (for/list ([line (in-list lines)] [i (in-naturals)])
                (define faces (vector-ref face-lines i))
                (if faces
                    (styled-line line faces)
                    (styled-line-from-string line #f)))])
        (list->vector
         (cons (styled-line-append (styled-line-from-string prompt #f)
                                   (car styled))
               (cdr styled))))
      (list->vector
       (for/list ([line (in-list lines)] [i (in-naturals)])
         (styled-line-from-string
          (if (= i 0) (string-append prompt line) line)
          #f)))))

(define (buoy-cursor-line-col b lines)
  (define ed (buoy-editor b))
  (define p (selection-point (editor-primary ed)))
  (define line (point-line p))
  (define col (point-column p))
  (define prompt-len (if (= line 0) (string-length (buoy-prompt b)) 0))
  (define len (styled-line-length (vector-ref lines line)))
  (values line (min (+ prompt-len col) len)))

;; Build all visual rows for the input content plus cursor visual row/col.
;; If the cursor sits just past a full wrapped row, append one empty vrow so
;; the cursor has a real screen row to live on (matches old buoy layout).
(define (buoy-input-model b)
  (define lines (buoy-styled-lines b))
  (define width (- (buoy-cols b) (buoy-col b)))
  (when (< width 1)
    (error 'buoy "invalid live width"))
  (define-values (cursor-line cursor-char-col)
    (buoy-cursor-line-col b lines))
  (define-values (cr-row cr-col)
    (line-cursor-position (styled-line-text (vector-ref lines cursor-line))
                          width cursor-char-col))
  (define line-vrows
    (for/list ([line (in-vector lines)] [i (in-naturals)])
      (define segs (wrap-segments (styled-line-text line) width))
      (define vr (for/list ([s (in-list segs)])
                   (vrow i (car s) (cdr s))))
      (if (and (= i cursor-line) (>= cr-row (length vr)))
          (append vr (list (vrow i width width)))
          vr)))
  (define offsets
    (let loop ([ls line-vrows] [off 0] [acc '()])
      (if (null? ls)
          (list->vector (reverse (cons off acc)))
          (loop (cdr ls) (+ off (length (car ls))) (cons off acc)))))
  (define all (append* line-vrows))
  (define cursor-abs-row (+ (vector-ref offsets cursor-line) cr-row))
  (values lines width all cursor-abs-row cr-col))

;; Convert projected rows to plain strings for buoy-layout.

(define (runs->plain runs)
  (define sorted (sort runs < #:key run-column))
  (define chars '())
  (define col 0)
  (for ([r (in-list sorted)])
    (define gap (max 0 (- (run-column r) col)))
    (for ([_ (in-range gap)]) (set! chars (cons #\space chars)))
    (for ([ch (in-string (run-text r))]) (set! chars (cons ch chars)))
    (set! col (+ (run-column r) (run-length r))))
  (list->string (reverse chars)))

;; ── immutable buoy state ──────────────────────────────────────────────
