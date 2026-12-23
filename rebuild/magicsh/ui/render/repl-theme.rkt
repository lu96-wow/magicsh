#lang racket

;;; magicsh/ui/render/repl-theme.rkt - semantic theme for s-expression input mode
;;;
;;; Roles come from editor/repl-scan.rkt (no ANSI):
;;;   bracket-depth-N           content background
;;;   bracket-depth-N-bracket   bracket glyph: brighter fg, same bg
;;;   bracket-depth-N-match     cursor pair: brightest fg + bold
;;;   syntax-*                  comments / strings / numbers / Racket keywords
;;;   word-color-N              stable same-word coloring
;;;
;;; Palette and layer composition live in ui/syntax-theme.rkt so shell mode
;;; shares the exact same ordering.

(require "../../editor/repl-scan.rkt"
         "syntax-theme.rkt")

(provide
 repl-role->face
 repl-scan->face-lines)

(define (repl-role->face role)
  (input-role->face role))

(define (repl-scan->face-lines scan cursor)
  (scan-layers->face-lines
   (repl-scan->matched-role-lines scan cursor)
   (repl-scan->syntax-role-lines scan)
   (repl-scan->word-role-lines scan)
   cursor))
