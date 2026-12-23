#lang racket

;;; magicsh/docs/command-docs.rkt - compatibility re-export
;;;
;;; Project documentation definitions live in magicsh/project-docs/catalog.rkt
;;; and its lookup/source logic lives in magicsh/project-docs/source.rkt.
;;; This module keeps the historical command-docs API available for callers
;;; and tests without mixing project docs with Racket docs lookup.

(require "../project-docs/source.rkt")

(provide
 builtin-doc-lines
 sh-def-doc-lines
 shell-function-doc-lines
 alias-doc-lines
 composition-doc-lines
 command-spec-local-lines
 repl-builtin-doc-lines
 project-topic-doc-lines)
