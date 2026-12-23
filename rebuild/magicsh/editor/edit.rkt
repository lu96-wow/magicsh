#lang racket

;;; rebuild/magicsh/editor/edit.rkt - pure multi-cursor editing operations
;;;
;;; Selections are normalized and edits are applied right-to-left.  Typed
;;; symbols optionally auto-pair through editor/pair.rkt (brackets/quotes,
;;; skip-over close, empty-pair backspace/delete).  Paste uses raw insertion.

(require racket/list
         "model.rkt"
         "state.rkt"
         "indent.rkt"
         "repl-scan.rkt"
         "pair.rkt")

(provide
 editor-insert editor-insert-typed editor-insert-newline
 editor-backspace editor-delete-forward
 editor-delete-word-backward editor-delete-word-forward
 editor-kill-to-end editor-kill-to-start)

;; One edit operation produced by an edit-fn: replace span and place the caret
;; at span-start advanced by caret-offset characters of the inserted text.
(struct edit-op (span caret-offset) #:transparent)

(define (replace-edit sp)
  (edit-op sp (string-length (span-text sp))))

(define (point-advance-in-text start text offset)
  (define prefix (substring text 0 (min offset (string-length text))))
  (define lines (string->lines prefix))
  (if (null? (cdr lines))
      (make-point (point-line start)
                  (+ (point-column start) (string-length (car lines))))
      (make-point (+ (point-line start) (sub1 (length lines)))
                  (string-length (last lines)))))

(define (resolve-pair-mode st mode)
  (or mode
      (current-input-mode)
      (input-mode-of-document (editor-state-document st))))

;; make-edit-fn : (document selection) -> #f | 'skip | edit-op
;;   #f     : no-op, caret stays at the selection point
;;   'skip  : no text change, caret moves one character right
;;   edit-op: apply the span and place the caret at offset
(define (editor-apply-selection-edits st make-edit-fn)
  (define doc0 (editor-state-document st))
  (define norm (selections-normalize (editor-state-selections st)))
  (define items (selections-items norm))
  (define primary-i (selections-primary-index norm))
  (define n (length items))
  ;; Decisions are computed against the original document so every caret sees
  ;; consistent surrounding text, then applied right-to-left.
  (define ops (for/list ([s (in-list items)]) (make-edit-fn doc0 s)))
  (define-values (doc processed changes any-op?)
    (for/fold ([doc doc0] [processed '()] [changes '()] [any-op? #f])
              ([i (in-range (sub1 n) -1 -1)])
      (define s (list-ref items i))
      (define op (list-ref ops i))
      (cond
        [(not op)
         (values doc (cons (cons i (selection-point s)) processed)
                 changes any-op?)]
        [(eq? op 'skip)
         (define p* (point-right doc (selection-point s)))
         (values doc (cons (cons i p*) processed) changes #t)]
        [else
         (define sp (edit-op-span op))
         (define offset (edit-op-caret-offset op))
         (if (and (string=? (span-text sp) "")
                  (point=? (span-start sp) (span-end sp)))
             (values doc (cons (cons i (selection-point s)) processed)
                     changes any-op?)
             (let-values ([(newdoc ch) (document-apply-span doc sp)])
               (define new-caret
                 (point-advance-in-text (span-start sp) (span-text sp) offset))
               (define mapped
                 (for/list ([pr (in-list processed)])
                   (define p* (change-map-point ch (cdr pr)))
                   (cons (car pr) (or p* (range-start (change-before ch))))))
               (values newdoc
                       (cons (cons i new-caret) mapped)
                       (cons ch changes)
                       #t)))])))
  (if any-op?
      (let* ([sorted (sort processed < #:key car)]
             [new-items (for/list ([p (in-list sorted)]) (caret (cdr p)))]
             [st* (editor-state doc
                                (make-selections new-items primary-i)
                                (editor-state-keymap st)
                                (editor-state-hooks st)
                                (editor-state-context st))])
        (when (pair? changes)
          (invoke-hook st* 'on-change (list (reverse changes))))
        (values st* (reverse changes)))
      (values st '())))

;; Raw insertion (paste, tab, multi-char text): no pairing transform.
(define (editor-insert st text)
  (unless (string? text) (error 'editor-insert "text must be string"))
  (if (string=? text "")
      st
      (let-values ([(st* changes)
                    (editor-apply-selection-edits
                     st
                     (λ (doc s)
                       (define-values (a b) (selection-range s))
                       (replace-edit (make-span a b text))))])
        st*)))

;; Single-character typed insertion with auto-pairing.  Only empty carets
;; participate; a non-empty selection is replaced normally without pairing.
(define (editor-insert-typed st text [mode #f])
  (unless (string? text) (error 'editor-insert-typed "text must be string"))
  (cond
    [(not (= (string-length text) 1))
     (editor-insert st text)]
    [else
     (define eff-mode (resolve-pair-mode st mode))
     (define c (string-ref text 0))
     (define norm (selections-normalize (editor-state-selections st)))
     (cond
       [(not (andmap caret? (selections-items norm)))
        (editor-insert st text)]
       [else
        (define-values (st* _changes)
          (editor-apply-selection-edits
           st
           (λ (doc s)
             (define pt (selection-point s))
             (case (pair-insert-action doc pt c eff-mode)
               [(skip) 'skip]
               [(pair)
                (define close (pair-close-char eff-mode c))
                (edit-op (make-span pt pt (string c close)) 1)]
               [else
                (replace-edit (make-span pt pt text))]))))
        st*])]))

;; Insert '\n' plus syntax-derived indentation for the source line/caret.
;; mode is 'shell | 'repl; when #f the buffer's leading '(' auto-detects mode.
;; Works per selection/caret so multi-cursor and selection replacement stay pure.
(define (editor-insert-newline st [mode #f])
  (let-values ([(st* _changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (define pt (selection-point s))
                   (define line-no (point-line pt))
                   (define col (point-column pt))
                   (define whole (document->string doc))
                   (define effective-mode
                     (or mode (input-mode-of-text whole)))
                   (define indent
                     (indent-for-newline whole line-no col effective-mode))
                   (replace-edit (make-span a b (string-append "\n" indent)))))])
    st*))

(define (editor-backspace st [mode #f])
  (define eff-mode (resolve-pair-mode st mode))
  (let-values ([(st* _changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let ([pl (point-left doc a)])
                         (cond
                           [(pair-backspace-delete? doc a eff-mode)
                            (replace-edit
                             (make-span pl (point-right doc a) ""))]
                           [(point=? pl a) #f]
                           [else (replace-edit (make-span pl a ""))])))))])
    st*))

(define (editor-delete-forward st [mode #f])
  (define eff-mode (resolve-pair-mode st mode))
  (let-values ([(st* _changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let ([pr (point-right doc a)])
                         (cond
                           [(pair-delete-forward? doc a eff-mode)
                            (define pr2 (point-right doc pr))
                            (replace-edit (make-span a pr2 ""))]
                           [(point=? pr a) #f]
                           [else (replace-edit (make-span a pr ""))])))))])
    st*))

(define (editor-delete-word-backward st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let ([wl (point-word-left doc a)])
                         (if (point=? wl a)
                             #f
                             (replace-edit (make-span wl a "")))))))])
    st*))

(define (editor-delete-word-forward st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let ([wr (point-word-right doc a)])
                         (if (point=? wr a)
                             #f
                             (replace-edit (make-span a wr "")))))))])
    st*))

(define (editor-kill-to-end st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let* ([line (point-line a)]
                              [col (point-column a)]
                              [len (document-line-length doc line)]
                              [nlines (document-line-count doc)])
                         (cond
                           [(< col len)
                            (replace-edit (make-span a (make-point line len) ""))]
                           [(< line (sub1 nlines))
                            (replace-edit
                             (make-span a (make-point (add1 line) 0) ""))]
                           [else #f])))))])
    st*))

(define (editor-kill-to-start st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (replace-edit (make-span a b ""))
                       (let* ([line (point-line a)]
                              [col (point-column a)])
                         (if (> col 0)
                             (replace-edit (make-span (make-point line 0) a ""))
                             #f)))))])
    st*))
