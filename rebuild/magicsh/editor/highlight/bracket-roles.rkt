#lang racket

;;; rebuild/magicsh/editor/highlight/bracket-roles.rkt - shared bracket depth / pair role vocabulary (pure)
;;;
;;; Roles are semantic symbols, not colors:
;;;   bracket-depth-N           content background at nesting depth N
;;;   bracket-depth-N-bracket   bracket glyph at depth N
;;;   bracket-depth-N-match     cursor bracket + strict partner
;;;
;;; Depth cycles through 8 colors.  Both the s-expression and shell scanners
;;; share this vocabulary so the theme is independent of input language.

(provide
 sexp-bracket-color-count
 bracket-color-count
 depth-index
 bracket-depth-role
 bracket-bracket-role
 bracket-match-role-of
 bracket-char-role?
 bracket-glyph-bg-role
 open-bracket? close-bracket?
 matching-close matching-open matches?)

(define bracket-color-count 8)
(define sexp-bracket-color-count bracket-color-count)

(define depth-role-table
  (for/vector ([i (in-range bracket-color-count)])
    (string->symbol (format "bracket-depth-~a" i))))
(define bracket-role-table
  (for/vector ([i (in-range bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-bracket" i))))
(define match-role-table
  (for/vector ([i (in-range bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-match" i))))

(define bracket-role->match-table
  (for/hash ([i (in-range bracket-color-count)])
    (values (vector-ref bracket-role-table i)
            (vector-ref match-role-table i))))
(define glyph-bg-role-table
  (for*/hash ([i (in-range bracket-color-count)]
              [r (in-list (list (vector-ref bracket-role-table i)
                                (vector-ref match-role-table i)))])
    (values r (vector-ref depth-role-table i))))

(define (depth-index level)
  (modulo (max 0 level) bracket-color-count))

(define (bracket-depth-role level)
  (vector-ref depth-role-table (depth-index level)))

(define (bracket-bracket-role level)
  (vector-ref bracket-role-table (depth-index level)))

(define (bracket-match-role-of role)
  (and role (hash-ref bracket-role->match-table role #f)))

(define (bracket-char-role? role)
  (and role (hash-ref bracket-role->match-table role #f) #t))

(define (bracket-glyph-bg-role role)
  (and role (hash-ref glyph-bg-role-table role #f)))

(define (open-bracket? ch)
  (and (char? ch) (memv ch '(#\( #\[ #\{)) #t))
(define (close-bracket? ch)
  (and (char? ch) (memv ch '(#\) #\] #\})) #t))
(define (matching-close open)
  (case open [(#\() #\)] [(#\[) #\]] [(#\{) #\}] [else #f]))
(define (matching-open close)
  (case close [(#\)) #\(] [(#\]) #\[] [(#\}) #\{] [else #f]))
(define (matches? open close) (eqv? (matching-close open) close))
