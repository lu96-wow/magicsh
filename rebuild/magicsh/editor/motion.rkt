#lang racket

;;; rebuild/magicsh/editor/motion.rkt - pure cursor movement operations

(require "model.rkt"
         "state.rkt")

(provide editor-move)

;; ── movement ──────────────────────────────────────────────────────────

(define (move-fn-for doc dir)
  (define nlines (document-line-count doc))
  (case dir
    [(left) (λ (p) (point-left doc p))]
    [(right) (λ (p) (point-right doc p))]
    [(word-left) (λ (p) (point-word-left doc p))]
    [(word-right) (λ (p) (point-word-right doc p))]
    [(doc-start) (λ (p) (make-point 0 0))]
    [(doc-end) (λ (p) (document-end-point doc))]
    [(home) (λ (p) (point-home doc p))]
    [(end) (λ (p) (point-end doc p))]
    [(up) (λ (p)
            (define l (point-line p))
            (if (> l 0)
                (make-point (sub1 l)
                            (min (point-column p)
                                 (document-line-length doc (sub1 l))))
                p))]
    [(down) (λ (p)
              (define l (point-line p))
              (if (< l (sub1 nlines))
                  (make-point (add1 l)
                              (min (point-column p)
                                   (document-line-length doc (add1 l))))
                  p))]
    [else (error 'editor-move "unknown direction: ~a" dir)]))

(define (editor-move st dir extend?)
  (define doc (editor-state-document st))
  (define f (move-fn-for doc dir))
  (define ss (editor-state-selections st))
  (define ss* (if extend?
                  (selections-extend ss f)
                  (selections-go ss f)))
  (define st* (editor-set-selections st (clamp-ss-to-doc doc ss*)))
  st*)
