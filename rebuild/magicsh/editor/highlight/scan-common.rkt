#lang racket

;;; rebuild/magicsh/editor/highlight/scan-common.rkt - shared helpers for input role scanners (pure)
;;;
;;; Both editor/repl-scan.rkt and editor/shell-scan.rkt produce parallel
;;; per-character role vectors and a strict bracket pair map.  This module
;;; keeps the common lookup / cursor-match / matched-role plumbing in one
;;; place so the two language scanners only own their lexical rules.

(require "bracket-roles.rkt")

(provide role-vector-at
         bracket-match-positions
         apply-match-roles)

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
