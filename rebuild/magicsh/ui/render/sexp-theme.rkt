#lang racket

;;; magicsh/ui/render/sexp-theme.rkt - semantic theme for s-expression input mode
;;;
;;; Roles come from editor/sexp-scan.rkt (no ANSI):
;;;   bracket-depth-N           content background
;;;   bracket-depth-N-bracket   bracket glyph: brighter fg, same bg
;;;   bracket-depth-N-match     cursor pair: brightest fg + bold
;;;   syntax-*                  comments / strings / numbers / Racket keywords
;;;   word-color-N              stable same-word coloring
;;;
;;; Palette and layer composition live in ui/syntax-theme.rkt so shell mode
;;; shares the exact same ordering.

(require "../../editor/sexp-scan.rkt"
         "syntax-theme.rkt")

(provide
 sexp-role->face
 sexp-scan->face-lines)

(define (sexp-role->face role)
  (input-role->face role))

(define (sexp-scan->face-lines scan cursor)
  (scan-layers->face-lines
   (sexp-scan->matched-role-lines scan cursor)
   (sexp-scan->syntax-role-lines scan)
   (sexp-scan->word-role-lines scan)
   cursor))
