#lang racket

;;; magicsh/ui/render/shell-theme.rkt - semantic theme for shell input mode
;;;
;;; Uses the same role -> face composition as s-expression mode
;;; (ui/syntax-theme.rkt): bracket depth background, cursor pair match,
;;; comments / strings / variables / operators / keywords.

(require "../../editor/shell-scan.rkt"
         "syntax-theme.rkt")

(provide
 shell-role->face
 shell-scan->face-lines)

(define (shell-role->face role)
  (input-role->face role))

(define (shell-scan->face-lines scan cursor)
  (scan-layers->face-lines
   (shell-scan->matched-role-lines scan cursor)
   (shell-scan->syntax-role-lines scan)
   (shell-scan->word-role-lines scan)
   cursor))
