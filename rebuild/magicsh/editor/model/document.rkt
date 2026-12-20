#lang racket

;;; rebuild/magicsh/editor/model/document.rkt - immutable document model, ranges, changes, spans, and edits
;;;
;;; Responsibility: document storage and pure edits/navigation; display width
;;; conversion is delegated to model/text.rkt.

(require racket/list
         racket/string
         "text.rkt"
         "point.rkt")

(provide
 (struct-out document) document? document-open document-empty
 document-lines-vec document-rev
 document-lines document->string document-revision
 document-line-count document-line-length document-char-count
 document-range-text document-change-text
 make-point point-clamp point<? point=? point<=?
 point-left point-right point-home point-end
 char-left-at char-right-at
 point-word-left point-word-right
 doc-ref
 (struct-out text-range) make-range range? range-start range-end
 range-normalize range-empty? range=? range-text
 (struct-out change) make-change change-empty? change-kind change-post-range
 change-map-point changes-map-point changes-map-point-literal
 (struct-out span) make-span span-after-position span->change
 document-apply-span document-replace document-insert document-delete
 document-replace-range document-edit
 point-display-col)

;; ── document ──────────────────────────────────────────────────────────

(struct document (lines-vec rev) #:transparent)

(define (document-open s)
  (document (list->vector (string->lines s)) 0))

(define (document-empty) (document-open ""))

(define (document-lines doc)
  (vector->list (document-lines-vec doc)))

(define (document->string doc)
  (lines->string (document-lines doc)))

(define (document-revision doc)
  (document-rev doc))

(define (document-line-count doc)
  (vector-length (document-lines-vec doc)))

(define (doc-ref doc i)
  (vector-ref (document-lines-vec doc) i))

(define (document-line-length doc line)
  (string-length (doc-ref doc line)))

(define (document-char-count doc)
  (for/sum ([l (in-vector (document-lines-vec doc))])
    (string-length l)))

(define (document-range-text doc r) (range-text doc r))
(define (document-change-text doc ch)
  (range-text doc (change-after ch)))

(define (document-next doc lines-vec)
  (document lines-vec (add1 (document-rev doc))))

;; ── point navigation ──────────────────────────────────────────────────

(define (point-left doc p)
  (define l (point-line p))
  (define c (point-column p))
  (cond
    [(> c 0) (make-point l (sub1 c))]
    [(> l 0) (make-point (sub1 l) (document-line-length doc (sub1 l)))]
    [else p]))

(define (point-right doc p)
  (define l (point-line p))
  (define c (point-column p))
  (cond
    [(< c (document-line-length doc l)) (make-point l (add1 c))]
    [(< l (sub1 (document-line-count doc))) (make-point (add1 l) 0)]
    [else p]))

(define (point-home doc p) (make-point (point-line p) 0))
(define (point-end doc p)
  (make-point (point-line p) (document-line-length doc (point-line p))))

(define (word-char? ch)
  (and ch
       (or (char-alphabetic? ch) (char-numeric? ch) (char=? ch #\_))))

(define (char-left-at doc p)
  (define l (point-line p))
  (define c (point-column p))
  (cond
    [(> c 0) (string-ref (doc-ref doc l) (sub1 c))]
    [(> l 0) #\newline]
    [else #f]))

(define (char-right-at doc p)
  (define l (point-line p))
  (define line (doc-ref doc l))
  (define c (point-column p))
  (cond
    [(< c (string-length line)) (string-ref line c)]
    [(< l (sub1 (document-line-count doc))) #\newline]
    [else #f]))

(define (point-word-left doc p)
  (define p1
    (let loop ([p p])
      (define ch (char-left-at doc p))
      (if (or (not ch) (word-char? ch))
          p
          (loop (point-left doc p)))))
  (let loop ([p p1])
    (define ch (char-left-at doc p))
    (if (and ch (word-char? ch))
        (loop (point-left doc p))
        p)))

(define (point-word-right doc p)
  (define p1
    (let loop ([p p])
      (define ch (char-right-at doc p))
      (if (or (not ch) (word-char? ch))
          p
          (loop (point-right doc p)))))
  (let loop ([p p1])
    (define ch (char-right-at doc p))
    (if (and ch (word-char? ch))
        (loop (point-right doc p))
        p)))

;; ── ranges / changes ──────────────────────────────────────────────────

(struct text-range (start end) #:transparent)

(define range-start text-range-start)
(define range-end text-range-end)
(define (range? x) (text-range? x))

(define (make-range a b)
  (if (point<=? a b) (text-range a b) (text-range b a)))

(define (range-normalize r)
  (make-range (range-start r) (range-end r)))

(define (range-empty? r)
  (point=? (range-start r) (range-end r)))

(define (range=? a b)
  (and (point=? (range-start a) (range-start b))
       (point=? (range-end a) (range-end b))))

(define (range-text doc r)
  (define a (range-start r))
  (define b (range-end r))
  (define l0 (point-line a))
  (define c0 (point-column a))
  (define l1 (point-line b))
  (define c1 (point-column b))
  (cond
    [(= l0 l1) (substring (doc-ref doc l0) c0 c1)]
    [else
     (string-join
      (for/list ([l (in-range l0 (add1 l1))])
        (define s (doc-ref doc l))
        (cond
          [(= l l0) (substring s c0)]
          [(= l l1) (substring s 0 c1)]
          [else s]))
      "\n")]))

(struct change (before after) #:transparent)

(define (make-change before after)
  (change (range-normalize before) (range-normalize after)))

(define (change-empty? ch)
  (and (range-empty? (change-before ch))
       (range-empty? (change-after ch))))

(define (change-kind ch)
  (define b? (not (range-empty? (change-before ch))))
  (define a? (not (range-empty? (change-after ch))))
  (cond
    [(and b? a?) 'replace]
    [b? 'delete]
    [a? 'insert]
    [else 'none]))

(define (change-post-range ch) (change-after ch))

(define (change-map-point ch p)
  (define b (change-before ch))
  (define a (change-after ch))
  (define bs (range-start b))
  (define be (range-end b))
  (define ae (range-end a))
  (cond
    [(point<=? p bs) p]
    [(point<? p be) #f]
    [else
     (cond
       [(= (point-line p) (point-line be))
        (make-point (point-line ae)
                    (+ (point-column ae)
                       (- (point-column p) (point-column be))))]
       [else
        (make-point (+ (point-line p)
                       (- (point-line ae) (point-line be)))
                    (point-column p))])]))

(define (changes-right-to-left changes)
  (sort changes
        (λ (a b)
          (point<? (range-start (change-before b))
                   (range-start (change-before a))))))

(define (changes-map-point changes p)
  (for/fold ([p p]) ([ch (in-list (changes-right-to-left changes))])
    (if (and (point=? p (range-start (change-before ch)))
             (range-empty? (change-before ch)))
        (range-end (change-after ch))
        (or (change-map-point ch p)
            (range-start (change-before ch))))))

(define (changes-map-point-literal changes p)
  (for/fold ([p p]) ([ch (in-list (changes-right-to-left changes))])
    (or (change-map-point ch p)
        (range-start (change-before ch)))))


;; ── spans / document edits ────────────────────────────────────────────

(struct span (start end text) #:transparent)

(define (make-span start end text)
  (if (point<=? start end)
      (span start end text)
      (span end start text)))

(define (span-after-position sp)
  (define s (span-start sp))
  (define lines (string->lines (span-text sp)))
  (define k (length lines))
  (if (= k 1)
      (make-point (point-line s)
                  (+ (point-column s) (string-length (car lines))))
      (make-point (+ (point-line s) (sub1 k))
                  (string-length (last lines)))))

(define (span->change sp)
  (make-change
   (make-range (span-start sp) (span-end sp))
   (make-range (span-start sp) (span-after-position sp))))

(define (text-splice-lines l0 c0 l1 c1 text)
  (define pieces (string->lines text))
  (define head (substring l0 0 c0))
  (define tail (substring l1 c1))
  (define k (length pieces))
  (cond
    [(= k 1) (list (string-append head (car pieces) tail))]
    [else
     (define first-line (string-append head (car pieces)))
     (define middle (drop-right (cdr pieces) 1))
     (define last-line (string-append (last pieces) tail))
     (append (list first-line) middle (list last-line))]))

(define (check-point doc p who)
  (define l (point-line p))
  (define c (point-column p))
  (unless (and (<= 0 l) (< l (document-line-count doc))
               (<= 0 c) (<= c (document-line-length doc l)))
    (error who "point out of range: ~a" p)))

(define (document-apply-span doc sp)
  (check-point doc (span-start sp) 'document-apply-span)
  (check-point doc (span-end sp) 'document-apply-span)
  (define s (span-start sp))
  (define e (span-end sp))
  (define l0 (point-line s))
  (define c0 (point-column s))
  (define l1 (point-line e))
  (define c1 (point-column e))
  (define l0s (doc-ref doc l0))
  (define l1s (doc-ref doc l1))
  (define new-lines (text-splice-lines l0s c0 l1s c1 (span-text sp)))
  (define old-vec (document-lines-vec doc))
  (define old-len (vector-length old-vec))
  (define after-start (add1 l1))
  (define slice-len (length new-lines))
  (define new-len (+ l0 slice-len (- old-len after-start)))
  (define new-vec (make-vector new-len))
  (vector-copy! new-vec 0 old-vec 0 l0)
  (for ([line (in-list new-lines)] [i (in-naturals l0)])
    (vector-set! new-vec i line))
  (vector-copy! new-vec (+ l0 slice-len) old-vec after-start old-len)
  (define new-doc (document-next doc new-vec))
  (values new-doc (span->change sp)))

(define (document-replace doc l0 c0 l1 c1 text)
  (define p0 (make-point l0 c0))
  (define p1 (make-point l1 c1))
  (check-point doc p0 'document-replace)
  (check-point doc p1 'document-replace)
  (document-apply-span doc (make-span p0 p1 text)))

(define (document-insert doc line col text)
  (document-replace doc line col line col text))

(define (document-delete doc l0 c0 l1 c1)
  (document-replace doc l0 c0 l1 c1 ""))

(define (document-replace-range doc r text)
  (define a (range-start r))
  (define b (range-end r))
  (document-replace doc
                    (point-line a) (point-column a)
                    (point-line b) (point-column b)
                    text))

(define (document-edit doc f)
  ;; f : document -> (values doc change) or doc; generic helper
  (define r (f doc))
  (if (document? r) r (car r)))

(define (point-display-col doc p)
  (define line (doc-ref doc (point-line p)))
  (string-range-display-width line 0 (point-column p)))

