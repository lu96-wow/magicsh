#lang racket

;;; magicsh/docs/text.rkt - centralized English UI/docs text
;;;
;;; Every user-visible string produced by the documentation subsystem lives
;;; here: section headers, status/error lines, missing-page diagnostics and
;;; helper/UI messages.  Keeping them in one pure data module makes wording
;;; consistent and guarantees the UI stays English-only.

(require racket/list
         racket/string)

(provide
 ;; section headers
 section-type section-signature section-contract section-usage
 section-description section-options section-examples section-notes
 section-definition section-target section-composition section-docs
 section-see-also section-local-definition section-man-1 section-keybindings

 ;; shared status / message values
 docs-empty-title
 docs-empty-lines
 docs-loading-line
 docs-loading-line?
 docs-error-line?

 ;; ready-to-use line builders
 docs-no-target-lines
 docs-no-documentation-lines
 docs-failed-lines
 docs-lookup-failure-lines
 docs-unknown-service-lines
 docs-helper-error-lines
 docs-helper-message-error-lines
 docs-helper-start-failure
 man-missing-lines
 racket-missing-doc-lines
 racket-doc-diagnostic-message-lines)

;; ── section headers ───────────────────────────────────────────────────

;; Racket-style public API docs use Signature / Contract + Documentation;
;; Usage is used for shell builtins; Examples/Notes/See Also are optional.
(define section-type "── Type ──")
(define section-contract "── Signature / Contract ──")
(define section-signature section-contract)
(define section-usage "── Usage ──")
(define section-docs "── Documentation ──")
(define section-description section-docs)
(define section-options "── Options ──")
(define section-examples "── Examples ──")
(define section-notes "── Notes ──")
(define section-see-also "── See Also ──")
(define section-definition "── Definition ──")
(define section-target "── Target ──")
(define section-composition "── Composition ──")
(define section-local-definition "── Local Definition ──")
(define section-man-1 "── man 1 ──")
(define section-keybindings "── Keybindings ──")

;; ── shared status / message values ────────────────────────────────────

(define docs-empty-title "No docs yet")
(define docs-empty-lines (list docs-empty-title))
(define docs-loading-line "(loading...)")

(define (docs-loading-line? line)
  (or (string=? line docs-loading-line)
      (string=? line "(loading…)")
      (string-contains? line "loading")))

(define docs-error-prefixes
  (list "No "
        "Documentation lookup failed"
        "(query failed)"
        "Unknown documentation service"
        "docs helper error"
        "docs helper failed"))

(define docs-error-needles
  (list "No manual entry"
        "no manual entry"
        "docs helper error"
        "docs helper failed"))

(define (docs-error-line? line)
  (and (string? line)
       (or (for/or ([p (in-list docs-error-prefixes)])
             (string-prefix? line p))
           (for/or ([n (in-list docs-error-needles)])
             (string-contains? line n)))))

;; ── ready-to-use line builders ────────────────────────────────────────

(define (docs-no-target-lines)
  (list "docs"
        section-docs
        "No identifier or command at cursor."))

(define (docs-no-documentation-lines name)
  (list name section-docs "(no documentation)"))

(define (docs-failed-lines name)
  (list name section-docs "(query failed)"))

(define (docs-lookup-failure-lines name message)
  (list name section-docs
        (format "Documentation lookup failed: ~a" message)))

(define (docs-unknown-service-lines name service)
  (list name section-docs
        (format "Unknown documentation service: ~a" service)))

(define (docs-helper-error-lines name message)
  (list name section-docs
        (format "docs helper error: ~a" message)))

(define (docs-helper-message-error-lines message)
  (list "docs" section-docs
        (format "docs helper message error: ~a" message)))

(define docs-helper-start-failure "docs helper failed to start")

(define (man-missing-lines name query-name)
  (list name
        section-man-1
        (format "No man(1) page found for ~a." query-name)
        "Install man and the matching manual pages (man-db / man-pages)."
        "Set MAGICSH_MAN to choose the man executable."))

(define (racket-missing-doc-lines name diagnostic-lines)
  (append
   (list name
         section-docs
         "No library documentation found for this identifier.")
   diagnostic-lines))

;; dirs-status : (listof (cons path string-ish)) where cdr is #t iff directory exists
;; blueboxes?  : boolean
;; termux?     : boolean
(define (racket-doc-diagnostic-message-lines dirs-status blueboxes? termux?)
  (append
   (list "Racket documentation directories:")
   (if (null? dirs-status)
       (list "  (none)")
       (for/list ([p (in-list dirs-status)])
         (format "  ~a ~a"
                 (car p)
                 (if (cdr p) "present" "missing"))))
   (list (format "blueboxes.rktd: ~a"
                 (if blueboxes? "present" "missing")))
   (if termux?
       (list "Termux: verify the Racket package includes docs; C docs need man + man-pages.")
       '())
   (list "If the documentation directory exists but the index is missing: raco setup --doc-index --pkgs <pkg>")))
