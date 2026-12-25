#lang racket

;;; magicsh/editor/highlight/scan-common.rkt - shared helpers for input role scanners (pure)
;;;
;;; Both editor/repl-scan.rkt and editor/shell-scan.rkt produce parallel
;;; per-character role vectors and a strict bracket pair map.  This module
;;; keeps the common lookup / cursor-match / matched-role plumbing in one
;;; place so the two language scanners only own their lexical rules.

(require "bracket-roles.rkt")

(provide role-vector-at
         make-role-vectors
         make-role-emitter
         paint-bracket!
         bracket-match-positions
         apply-match-roles)

;; Allocate the three parallel per-character role vectors for a list of lines.
(define (make-role-vectors lines)
  (define len (length lines))
  (define (blank-vectors)
    (for/vector ([line (in-list lines)])
      (make-vector (string-length line) #f)))
  (values (blank-vectors) (blank-vectors) (blank-vectors)))

(define (paint-bracket! roles line i level)
  (when (>= level 0)
    (vector-set! (vector-ref roles line) i (bracket-bracket-role level))))

;; Shared per-line role writers.  Content depth is `(sub1 (length stack))`;
;; a leading close bracket paints at depth -1 and receives no depth role.
(define (make-role-emitter roles syntax word line n)
  (define (content-depth stk) (sub1 (length stk)))
  (define (emit! i stk sr wr)
    (define depth (content-depth stk))
    (when (>= depth 0)
      (vector-set! (vector-ref roles line) i (bracket-depth-role depth)))
    (when sr (vector-set! (vector-ref syntax line) i sr))
    (when wr (vector-set! (vector-ref word line) i wr)))
  (define (emit-range! a b stk sr wr)
    (define end (min b n))
    (define depth (content-depth stk))
    (define depth-role (and (>= depth 0) (bracket-depth-role depth)))
    (define rv (vector-ref roles line))
    (define sv (and sr (vector-ref syntax line)))
    (define wv (and wr (vector-ref word line)))
    (for ([k (in-range a end)])
      (when depth-role (vector-set! rv k depth-role))
      (when sv (vector-set! sv k sr))
      (when wv (vector-set! wv k wr))))
  (values emit! emit-range!))

(define (role-vector-at vec line col)
  (and (>= line 0) (< line (vector-length vec))
       (let ([rv (vector-ref vec line)])
         (and (>= col 0) (< col (vector-length rv))
              (vector-ref rv col)))))

;; Cursor on a bracket, or immediately after it: return both matched
;; positions as ((line . col) partner ...), or '().
(define (bracket-match-positions role-at pair-at cursor)
  (cond
    [(not cursor) '()]
    [else
     (define line (car cursor))
     (define col (cdr cursor))
     (define (try c)
       (and (>= c 0)
            (let ([role (role-at line c)])
              (and (bracket-char-role? role)
                   (let ([other (pair-at line c)])
                     (and other (list (cons line c) other)))))))
     (or (try col) (try (sub1 col)) '())]))

;; Copy the base bracket-role lines and replace matched positions with their
;; bracket-depth-N-match role.
(define (apply-match-roles base role-at positions)
  (if (null? positions)
      base
      (let ([lines (for/vector ([rv (in-vector base)]) (vector-copy rv))])
        (for ([pos (in-list positions)])
          (define ln (car pos))
          (define col (cdr pos))
          (define match-role (bracket-match-role-of (role-at ln col)))
          (when match-role
            (vector-set! (vector-ref lines ln) col match-role)))
        lines)))
