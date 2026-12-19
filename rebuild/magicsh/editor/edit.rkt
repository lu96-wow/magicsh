#lang racket

;;; rebuild/magicsh/editor/edit.rkt - pure multi-cursor editing operations

(require racket/list
         "model.rkt"
         "state.rkt"
         "indent.rkt"
         "sexp-scan.rkt")

(provide
 editor-insert editor-insert-newline
 editor-backspace editor-delete-forward
 editor-delete-word-backward editor-delete-word-forward
 editor-kill-to-end editor-kill-to-start)

(define (editor-apply-selection-edits st make-span-fn)
  (define doc0 (editor-state-document st))
  (define norm (selections-normalize (editor-state-selections st)))
  (define items (selections-items norm))
  (define primary-i (selections-primary-index norm))
  (define n (length items))
  (define-values (doc processed changes any?)
    (for/fold ([doc doc0] [processed '()] [changes '()] [any? #f])
              ([i (in-range (sub1 n) -1 -1)])
      (define s (list-ref items i))
      (define sp (make-span-fn doc s))
      (if (or (not sp)
              (and (string=? (span-text sp) "")
                   (point=? (span-start sp) (span-end sp))))
          (values doc
                  (cons (cons i (selection-point s)) processed)
                  changes
                  any?)
          (let-values ([(newdoc ch) (document-apply-span doc sp)])
            (define new-caret (range-end (change-after ch)))
            (define mapped
              (for/list ([pr (in-list processed)])
                (define p* (change-map-point ch (cdr pr)))
                (cons (car pr) (or p* (range-start (change-before ch))))))
            (values newdoc
                    (cons (cons i new-caret) mapped)
                    (cons ch changes)
                    #t)))))
  (if any?
      (let* ([sorted (sort processed < #:key car)]
             [new-items (for/list ([p (in-list sorted)]) (caret (cdr p)))]
             [st* (editor-state doc
                                (make-selections new-items primary-i)
                                (editor-state-keymap st)
                                (editor-state-hooks st)
                                (editor-state-context st))])
        (invoke-hook st* 'on-change (list changes))
        (values st* (reverse changes)))
      (values st '())))

(define (editor-insert st text)
  (unless (string? text) (error 'editor-insert "text must be string"))
  (if (string=? text "")
      st
      (let-values ([(st* changes)
                    (editor-apply-selection-edits
                     st
                     (λ (doc s)
                       (define-values (a b) (selection-range s))
                       (make-span a b text)))])
        st*)))

;; Insert '\n' plus syntax-derived indentation for the source line/caret.
;; mode is 'shell | 'sexp; when #f the buffer's leading '(' auto-detects mode.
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
                   (make-span a b (string-append "\n" indent))))])
    st*))

(define (editor-backspace st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let ([pl (point-left doc a)])
                         (if (point=? pl a) #f (make-span pl a ""))))))])
    st*))

(define (editor-delete-forward st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let ([pr (point-right doc a)])
                         (if (point=? pr a) #f (make-span a pr ""))))))])
    st*))

(define (editor-delete-word-backward st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let ([wl (point-word-left doc a)])
                         (if (point=? wl a) #f (make-span wl a ""))))))])
    st*))

(define (editor-delete-word-forward st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let ([wr (point-word-right doc a)])
                         (if (point=? wr a) #f (make-span a wr ""))))))])
    st*))

(define (editor-kill-to-end st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let* ([line (point-line a)]
                              [col (point-column a)]
                              [len (document-line-length doc line)]
                              [nlines (document-line-count doc)])
                         (cond
                           [(< col len)
                            (make-span a (make-point line len) "")]
                           [(< line (sub1 nlines))
                            (make-span a (make-point (add1 line) 0) "")]
                           [else #f])))))])
    st*))

(define (editor-kill-to-start st)
  (let-values ([(st* changes)
                (editor-apply-selection-edits
                 st
                 (λ (doc s)
                   (define-values (a b) (selection-range s))
                   (if (not (point=? a b))
                       (make-span a b "")
                       (let* ([line (point-line a)]
                              [col (point-column a)])
                         (if (> col 0)
                             (make-span (make-point line 0) a "")
                             #f)))))])
    st*))
