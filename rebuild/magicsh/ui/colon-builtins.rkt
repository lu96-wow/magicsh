#lang racket

;;; rebuild/magicsh/ui/colon-builtins.rkt
;;;
;;; Built-in colon display commands (:env / :help / :mode / :theme / snapshot).
;;; Kept separate from controller so domain input dispatch does not carry the
;;; config-diff / snapshot details inline.

(require racket/string
         "../session.rkt"
         "state.rkt"
         "context.rkt"
         "theme.rkt"
         "prompt-sync.rkt")

(provide
 apply-colon-builtin
 ui-current-config-diff)

(define (ui-current-config-diff ctx)
  (session-config-diff (ui-context-session ctx)))

(define (apply-colon-builtin base ctx name args)
  (define caps (ui-context-capabilities ctx))
  (define (add-notice msg)
    (ui-state-set-notices base (append (ui-state-notices base) (list msg))))
  (define (notice msg)
    (values (add-notice msg) ctx #f))
  (case name
    [("env" "diff")
     (values (ui-state-open-config-diff base (ui-current-config-diff ctx)) ctx #f)]
    [("help")
     (values (ui-state-open-help base) ctx #f)]
    [("close")
     (values (ui-state-close-panels base) ctx #f)]
    [("clear")
     (values (ui-state-clear-notices base) ctx #f)]
    [("mode")
     (define which (and (pair? args) (car args)))
     (cond
       [(equal? which "shell")
        (values (ui-state-with-mode base ctx 'shell #f) ctx #f)]
       [(equal? which "sexp")
        (values (ui-state-with-mode base ctx 'sexp #t) ctx #f)]
       [else (notice "usage: :mode shell|sexp")])]
    [("theme")
     (define which (and (pair? args) (car args)))
     (define preset (and which (theme-preset (string->symbol which))))
     (cond
       [preset (values (ui-state-with-theme base ctx preset) ctx #f)]
       [else
        (notice (format "unknown theme: ~a (available: ~a)"
                        (or which "")
                        (string-join (map symbol->string theme-preset-names) " ")))])]
    [("snapshot-save")
     (define path (string-join args " "))
     (cond
       [(string=? path "") (notice "usage: :snapshot-save FILE")]
       [else
        (define-values (sess* msg)
          ((ui-capabilities-save-snapshot! caps)
           (ui-context-session ctx) path))
        (values (add-notice msg)
                (ui-context-with-session ctx sess*)
                #f)])]
    [("snapshot-load")
     (define path (string-join args " "))
     (cond
       [(string=? path "") (notice "usage: :snapshot-load FILE")]
       [else
        (define-values (sess* msg)
          ((ui-capabilities-load-snapshot! caps)
           (ui-context-session ctx) path))
        (values (add-notice msg)
                (ui-context-with-session ctx sess*)
                #f)])]
    [else
     (notice (format "unknown display command: :~a" name))]))
