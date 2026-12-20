#lang racket

;;; rebuild/magicsh/ui/completion.rkt - pure completion model + bottom document layout
;;;
;;; Data flow mirrors edit-tui/plugins/completion-display.rkt, adapted to
;;; magicsh's bottom-docked completion window:
;;;   input text/cursor -> prefix -> candidate pool filter -> completion-state
;;;   completion-state + window content rect -> visible document layout
;;;
;;; This module is pure: it never reads session state or writes terminal IO.
;;; Candidate pools are supplied by the caller (controller derives them from
;;; config-env + mode keywords).

(require racket/list
         racket/string
         (only-in tui/base-char/screen/width char-width)
         "geometry.rkt")

(provide
 (struct-out completion-state)
 empty-completion-state
 completion-prefix-at
 completion-filter
 completion-has-other?
 completion-update-state
 completion-move-state
 completion-closed-state
 visible-window
 completion-window-rect
 (struct-out completion-document)
 layout-completion-document
 fit-line)

;; open?          : boolean
;; candidates     : listof string
;; index          : selected candidate index
;; prefix         : current word prefix before cursor
;; prefix-start   : char column where prefix starts on current line
;; target-line    : cursor logical line
;; target-col     : cursor char column
;; scroll-start   : first visible candidate index
;; meta           : provenance / extension data
(struct completion-state
  (open? candidates index prefix prefix-start
   target-line target-col scroll-start meta)
  #:transparent)

(define empty-completion-state
  (completion-state #f '() 0 "" 0 0 0 0 (hash)))

(define (completion-closed-state [meta (hash)])
  (completion-state #f '() 0 "" 0 0 0 0 meta))

;; ── prefix extraction ─────────────────────────────────────────────────

(define shell-delimiters
  (list #\space #\tab #\newline #\return
        #\; #\| #\& #\< #\> #\( #\) #\{ #\} #\[ #\]
        #\' #\" #\` #\=))

(define sexp-delimiters
  (list #\space #\tab #\newline #\return
        #\( #\) #\[ #\] #\{ #\}
        #\' #\" #\` #\, #\;))

(define (delimiter? mode ch)
  (if (eq? mode 'sexp)
      (and (memv ch sexp-delimiters) #t)
      (and (memv ch shell-delimiters) #t)))

;; Current word prefix ending at cursor char column `col` on `line`.
;; -> (values prefix start-column)
(define (completion-prefix-at line col mode)
  (define n (min (max 0 col) (string-length line)))
  (let loop ([i n])
    (cond
      [(zero? i) (values (substring line 0 n) 0)]
      [else
       (define ch (string-ref line (sub1 i)))
       (if (delimiter? mode ch)
           (values (substring line i n) i)
           (loop (sub1 i)))])))

;; ── candidate filtering ───────────────────────────────────────────────

(define (string-prefix? s prefix)
  (and (>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (completion-filter pool prefix)
  (define cleaned
    (remove-duplicates
     (filter (λ (s) (and (string? s) (string-prefix? s prefix)))
             pool)))
  (sort cleaned string<?))

(define (completion-has-other? candidates prefix)
  (for/or ([c (in-list candidates)]) (not (string=? c prefix))))

;; Build next completion state from current prefix + filtered candidates.
;; Menu opens only when the prefix is non-empty and there is at least one
;; candidate that differs from the typed prefix (otherwise it would just echo
;; the already-complete word).
(define (completion-update-state old candidates prefix prefix-start
                                line col)
  (define cands (if (list? candidates) candidates '()))
  (define open? (and (positive? (string-length prefix))
                     (pair? cands)
                     (completion-has-other? cands prefix)))
  (cond
    [(not open?)
     (completion-closed-state)]
    [else
     (define old-prefix (and (completion-state? old)
                             (completion-state-prefix old)))
     (define old-index (and (completion-state? old)
                            (if (equal? old-prefix prefix)
                                (completion-state-index old)
                                0)))
     (define idx (max 0 (min (or old-index 0) (sub1 (length cands)))))
     (define old-scroll (and (completion-state? old)
                             (if (equal? old-prefix prefix)
                                 (completion-state-scroll-start old)
                                 0)))
     (completion-state #t cands idx prefix prefix-start line col
                       (or old-scroll 0) (hash))]))

;; Move selection by step and adjust scroll-start using the visible content
;; height.  Wraps modulo candidate count (edit-tui completion behavior).
(define (completion-move-state cs step height)
  (cond
    [(or (not (completion-state? cs))
         (not (completion-state-open? cs))
         (null? (completion-state-candidates cs)))
     cs]
    [else
     (define cands (completion-state-candidates cs))
     (define n (length cands))
     (define idx (modulo (+ (completion-state-index cs) step) n))
     (define-values (start _end)
       (visible-window n idx (max 1 height)
                       (completion-state-scroll-start cs)))
     (struct-copy completion-state cs [index idx] [scroll-start start])]))

;; ── bottom-window geometry ────────────────────────────────────────────

(define completion-max-rows 6)

;; Outer rect of the bottom-docked completion window.  Even when hidden a
;; stable bottom rect is kept so focus/hit geometry is always well-defined.
(define (completion-window-rect rows cols visible? count
                                [max-rows completion-max-rows])
  (define r (max 1 (max 1 rows)))
  (define c (max 1 (max 1 cols)))
  (define max-h (max 1 (min max-rows (sub1 r))))
  (define content-h
    (if (and visible? (positive? count))
        (max 1 (min count max-h))
        (min 1 max-h)))
  (define outer-h (min r (+ content-h 2)))
  (rect 0 (max 0 (- r outer-h)) c outer-h))

;; ── visible window / document layout ──────────────────────────────────

;; Pure scroll window (same semantics as edit-tui completion-display):
;; keep selected item inside [start, start+height).
;; count / index / height / scroll-start -> (values start end)
(define (visible-window count index height scroll-start)
  (define h (max 1 height))
  (cond
    [(<= count 0) (values 0 0)]
    [(<= count h) (values 0 count)]
    [else
     (define idx (max 0 (min index (sub1 count))))
     (define max-start (- count h))
     (define start0 (max 0 (min scroll-start max-start)))
     (define start
       (cond
         [(< idx start0) idx]
         [(>= idx (+ start0 h)) (min max-start (add1 (- idx h)))]
         [else start0]))
     (values start (min count (+ start h)))]))

(define (fit-line s width)
  (define w (max 0 width))
  (define out
    (let loop ([cs (string->list s)] [used 0] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [else
         (define ch (car cs))
         (define cw (char-width ch))
         (cond
           [(> (+ used cw) w) (list->string (reverse acc))]
           [else (loop (cdr cs) (+ used cw) (cons ch acc))])])))
  (define used
    (for/sum ([ch (in-string out)]) (char-width ch)))
  (string-append out (make-string (max 0 (- w used)) #\space)))

(struct completion-document
  (inner-width inner-height scroll-start lines faces cursor-row)
  #:transparent)

;; Render candidates into fixed inner width/height; lines are padded/truncated
;; to inner-width, faces are semantic role symbols aligned with lines.
(define (layout-completion-document candidates index width height
                                     [scroll-start 0])
  (define w (max 1 width))
  (define h (max 1 height))
  (define count (length candidates))
  (define idx (if (positive? count)
                  (max 0 (min index (sub1 count)))
                  0))
  (define-values (start end)
    (visible-window count idx h scroll-start))
  (define visible
    (for/list ([c (in-list candidates)]
               [i (in-naturals)]
               #:when (and (>= i start) (< i end)))
      c))
  (define lines
    (for/list ([c (in-list visible)]) (fit-line c w)))
  (define cursor-row (- idx start))
  (define faces
    (for/list ([i (in-range (length lines))])
      (if (= i cursor-row) 'completion-selected 'completion)))
  (completion-document w h start lines faces cursor-row))
