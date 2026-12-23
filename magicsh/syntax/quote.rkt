#lang racket

;;; magicsh/syntax/quote.rkt - quote values as single POSIX shell words
;;;
;;; Pure helper shared by shell completion and the s-expression API.  The
;;; result is safe to substitute into sh-parse source via ~a: shell operators
;;; such as ||, |, ; and &, globs, variables, spaces and quotes stay literal.

(require racket/string)

(provide
 sh-quote)

(define safe-word-rx #px"^[A-Za-z0-9_./:=+,@%-]+$")
;; a bare NAME=VALUE word is an assignment in command position, so quote it
(define assignment-word-rx #px"^[A-Za-z_][A-Za-z0-9_]*=")

;; Quote STRING as one POSIX shell word using single quotes when needed.
;; The single-quote escape sequence is '\'' (close, escaped quote, reopen).
(define (sh-quote string)
  (unless (string? string)
    (error 'sh-quote "expected string, got: ~s" string))
  (cond
    [(string=? string "") "''"]
    [(and (regexp-match? safe-word-rx string)
          (not (regexp-match? assignment-word-rx string)))
     string]
    [else
     (string-append "'"
                    (string-replace string "'" "'\\''")
                    "'")]))
