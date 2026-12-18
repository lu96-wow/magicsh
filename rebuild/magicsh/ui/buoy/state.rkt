#lang racket

;;; magicsh - immutable buoy state and geometry updates

(require "../workspace.rkt"
         "../styled.rkt"
         "../prompt.rkt"
         "../../editor/commands.rkt"
         "../../editor/state.rkt")

(provide
 (struct-out buoy) make-buoy
 buoy-rows buoy-cols buoy-row buoy-col
 buoy-prompt buoy-input-mode
 buoy-reserve buoy-height buoy-active? buoy-editor buoy-frame
 buoy-set-editor buoy-set-prompt buoy-set-input-mode
 buoy-set-reserve buoy-set-position
 buoy-resize buoy-reset-input
 buoy-workspace)

(struct buoy
  (rows cols row col prompt-line reserve height active editor frame
   input-mode input-mode-locked?)
  #:transparent)

;; Text form of the prompt (backwards-compatible string accessor).
(define (buoy-prompt b)
  (styled-line->string (buoy-prompt-line b)))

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
  (buoy rows cols r c
        (prompt-spec->styled-line prompt)
        reserve 0 #f editor #f 'shell #f))

(define (buoy-workspace b)
  (make-workspace (buoy-rows b) (buoy-cols b)
                  #:reserve (buoy-reserve b)))

(define (buoy-set-editor b st)
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt-line b) (buoy-reserve b) (buoy-height b)
        (buoy-active b) st (buoy-frame b) (buoy-input-mode b) (buoy-input-mode-locked? b)))

(define (buoy-set-prompt b s)
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (prompt-spec->styled-line s)
        (buoy-reserve b) (buoy-height b) (buoy-active b)
        (buoy-editor b) (buoy-frame b) (buoy-input-mode b) (buoy-input-mode-locked? b)))

(define (buoy-set-input-mode b mode [locked? (buoy-input-mode-locked? b)])
  (unless (memq mode '(shell sexp))
    (error 'buoy-set-input-mode "input mode must be 'shell or 'sexp, got: ~s" mode))
  (unless (and (boolean? locked?) (or (not locked?) (eq? mode 'sexp)))
    (error 'buoy-set-input-mode "locked mode requires 'sexp mode"))
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt-line b) (buoy-reserve b) (buoy-height b)
        (buoy-active b) (buoy-editor b) (buoy-frame b) mode locked?))

(define (buoy-set-reserve b n)
  (unless (and (exact-nonnegative-integer? n) (< n (buoy-rows b)))
    (error 'buoy-set-reserve "invalid reserve: ~a" n))
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt-line b) n (buoy-height b) (buoy-active b)
        (buoy-editor b) (buoy-frame b) (buoy-input-mode b) (buoy-input-mode-locked? b)))

(define (buoy-set-position b row col)
  (buoy (buoy-rows b) (buoy-cols b)
        (max 0 (min row (sub1 (buoy-rows b))))
        (max 0 (min col (sub1 (buoy-cols b))))
        (buoy-prompt-line b) (buoy-reserve b) 0
        (buoy-active b) (buoy-editor b) (buoy-frame b) (buoy-input-mode b) (buoy-input-mode-locked? b)))

(define (buoy-reset-input b)
  (buoy (buoy-rows b) (buoy-cols b) (buoy-row b) (buoy-col b)
        (buoy-prompt-line b) (buoy-reserve b) (buoy-height b)
        #t (editor-reset-empty (buoy-editor b)) (buoy-frame b)
        (buoy-input-mode b) (buoy-input-mode-locked? b)))

(define (buoy-resize b rows cols)
  (unless (and (exact-positive-integer? rows) (exact-positive-integer? cols))
    (error 'buoy-resize "invalid terminal size"))
  (define reserve (min (buoy-reserve b) (sub1 rows)))
  (buoy rows cols
        (max 0 (min (buoy-row b) (sub1 rows)))
        (max 0 (min (buoy-col b) (sub1 cols)))
        (buoy-prompt-line b) reserve (buoy-height b) (buoy-active b)
        (buoy-editor b) #f (buoy-input-mode b) (buoy-input-mode-locked? b)))

