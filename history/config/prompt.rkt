#lang racket

;;; magicsh - prompt configuration
;;;
;;; Edit this file to customize the shell and s-exp prompts.  Prompts can be plain
;;; strings, styled-line values, or bytes/ops produced by racket-tui's
;;; format-* helpers.  Use (work-path) to show the current working directory
;;; and return a thunk (λ () ...) for prompts that should refresh dynamically.
;;;
;;; Examples:
;;;   (format-rgb-fg 122 162 247 "magicsh")          ; true-color foreground
;;;   (format-rgb-fg-bg 1 2 3 4 5 6 "x")             ; foreground + background
;;;   (format-256-fg 46 "text")                      ; 256-color foreground
;;;   (bytes-append format-bold #"magicsh" format-reset)
;;;
;;; The char backend (tui/char) format-* ops work too, e.g.
;;;   (ops-append format-bold (format-rgb-fg 122 162 247 "magicsh"))

(require tui/base/ansi/ansi-format
         "../magicsh/global-state.rkt"
         "../magicsh/ui/prompt.rkt")

(provide shell-prompt sexp-prompt user-prompt-config)

(define shell-prompt
  (λ ()
    (bytes-append
     format-bold
     (format-rgb-fg-base 122 162 247)
     #"magicsh"
     format-reset
     (format-rgb-fg 110 118 129 (string-append ":" (work-path)))
     (format-rgb-fg 189 147 249 " $ "))))

(define sexp-prompt
  (bytes-append
   format-bold
   (format-rgb-fg-base 122 162 247)
   #"magicsh"
   format-reset
   (format-rgb-fg 198 160 246 "(sexp)")
   (format-rgb-fg 189 147 249 "> ")))

(define user-prompt-config
  (make-prompt-config #:shell-prompt shell-prompt
                      #:sexp-prompt sexp-prompt))
