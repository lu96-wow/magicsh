#lang racket

;;; magicsh/exec/parse.rkt
;;;
;;; Turn shell surface syntax into first-class shell computations so parsed
;;; shell commands can be used directly from s-expression definitions:
;;;
;;;   (define-sh a (sh-parse "ls -a | grep ."))
;;;   (define-sh (search pat) (sh-parse "ls -a | grep -- ~a" pat))
;;;
;;; `sh-parse` is the bridge for shell surface syntax that intentionally has
;;; no native repl constructor (redirections, heredoc, background, shell
;;; control-flow/function syntax, assignments, arithmetic, word expansion).
;;; It is lazy: it only parses and builds a sh-comp.  The returned computation
;;; resolves variables/commands/config-env at execution time, just like normal
;;; shell source.  Extra arguments use Racket `format` placeholders (`~a`, ...)
;;; in order.  It is a bridge to the same sh-comp/transform executor, not a
;;; second interpreter.

(require "../syntax/parser.rkt"
         "transform.rkt")

(provide
 sh-parse
 sh-parse-ast
 ;; legacy aliases (kept for existing snapshots/configs)
 shell-parse
 shell-parse-ast)

;; Parse shell source into its surface AST without building a computation.
;; This function never reads config-env/runtime-env.
(define (sh-parse-ast source)
  (unless (string? source)
    (error 'sh-parse-ast "expected shell source string, got: ~s" source))
  (parse-shell source))

;; (sh-parse source) -> sh-comp
;; (sh-parse source arg ...) -> sh-comp with Racket format
;; placeholders (~a, ...) substituted from args in order.  No shell environment
;; is read at parse time.
(define (sh-parse source . args)
  (unless (string? source)
    (error 'sh-parse "expected shell source string, got: ~s" source))
  (define effective-source
    (cond
      [(null? args) source]
      [else (apply format source args)]))
  (source->computation effective-source))

;; Deprecated names from before the sh-* API unification.
(define shell-parse sh-parse)
(define shell-parse-ast sh-parse-ast)
