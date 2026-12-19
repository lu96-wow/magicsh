#lang racket

;;; rebuild/magicsh/editor/model.rkt - public editor model API
;;;
;;; Aggregates text/width helpers, points, documents, and selections.

(require "model/text.rkt"
         "model/point.rkt"
         "model/document.rkt"
         "model/selection.rkt")

(provide
 (all-from-out "model/text.rkt")
 (all-from-out "model/point.rkt")
 (all-from-out "model/document.rkt")
 (all-from-out "model/selection.rkt"))
