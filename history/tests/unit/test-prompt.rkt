#lang racket

;;; Unit tests for configurable/styled prompts and work-path integration.

(require rackunit
         racket/string
         racket/file
         (only-in tui key-event no-mods mods)
         (only-in tui/base/ansi/ansi-format
                  format-rgb-fg format-rgb-fg-bg format-rgb-fg-base
                  format-256-fg format-bold format-reset)
         (prefix-in ch: tui/base-char/ansi/ansi-format)
         (prefix-in ch-ops: tui/base-char/screen/ops)
         "../../magicsh/ui/prompt.rkt"
         "../../magicsh/ui/styled.rkt"
         "../../magicsh/ui/buoy/state.rkt"
         "../../magicsh/ui/buoy/view.rkt"
         "../../magicsh/ui/buoy/plans.rkt"
         "../../magicsh/ui/op.rkt"
         "../../magicsh/repl/state.rkt"
         "../../magicsh/repl/effects.rkt"
         "../../magicsh/global-state.rkt"
         "../../magicsh/editor/model.rkt"
         "../../magicsh/editor/state.rkt"
         "../../magicsh/editor/command.rkt"
         (prefix-in sh: "../../magicsh/shell/command.rkt")
         "../../config/main.rkt")

(define (face-of line i) (styled-line-face line i))

(test-case "ANSI bytes from racket-tui format-* become semantic faces"
  (define l (prompt-spec->styled-line (format-rgb-fg 10 20 30 "hi")))
  (check-equal? (styled-line->string l) "hi")
  (check-equal? (face-fg (face-of l 0)) (rgb 10 20 30))
  (check-equal? (face-bg (face-of l 0)) #f)
  (check-equal? (face-attrs (face-of l 0)) '())

  (define l2
    (prompt-spec->styled-line
     (bytes-append format-bold
                   (format-rgb-fg-base 1 2 3)
                   #"x"
                   format-reset)))
  (check-equal? (styled-line->string l2) "x")
  (check-equal? (face-fg (face-of l2 0)) (rgb 1 2 3))
  (check-equal? (face-attrs (face-of l2 0)) '(bold))

  (define l3
    (prompt-spec->styled-line (format-rgb-fg-bg 1 2 3 4 5 6 "z")))
  (check-equal? (face-fg (face-of l3 0)) (rgb 1 2 3))
  (check-equal? (face-bg (face-of l3 0)) (rgb 4 5 6))

  (define l4 (prompt-spec->styled-line (format-256-fg 42 "q")))
  (check-equal? (face-fg (face-of l4 0)) 42)

  ;; plain strings stay lazy (no face vector)
  (define l5 (prompt-spec->styled-line "plain> "))
  (check-equal? (styled-line->string l5) "plain> ")
  (check-false (styled-line-faces l5)))

(test-case "tui/char format-* ops are accepted directly"
  (define ops
    (ch-ops:ops-append ch:format-bold (ch:format-rgb-fg 11 22 33 "ok")))
  (define l (prompt-spec->styled-line ops))
  (check-equal? (styled-line->string l) "ok")
  (check-equal? (face-fg (face-of l 0)) (rgb 11 22 33))
  (check-equal? (face-attrs (face-of l 0)) '(bold)))

(test-case "prompt thunks can use work-path dynamically"
  (define old-cwd (current-directory))
  (define old-path (work-path))
  (define tmp (make-temporary-directory "magicsh-prompt-~a"))
  (dynamic-wind
    void
    (λ ()
      (set-work-path! (path->string tmp))
      (define l
        (prompt-spec->styled-line
         (λ () (format "~a > " (work-path)))))
      (check-equal? (styled-line->string l) (format "~a > " (path->string tmp))))
    (λ ()
      (set-work-path! old-path)
      (current-directory old-cwd)
      (with-handlers ([exn? void]) (delete-directory/files tmp)))))

(test-case "styled prompt renders through buoy with faces and correct cursor"
  (define prompt (prompt-spec->styled-line (format-rgb-fg 5 6 7 "> ")))
  (define b0 (make-buoy 8 30 0 0 prompt))
  (define b1 (buoy-set-editor b0 (editor-set-text (buoy-editor b0) "hi")))
  (define-values (lines _width all cr-row cr-col) (buoy-input-model b1))
  (define line0 (vector-ref lines 0))
  (check-equal? (styled-line->string line0) "> hi")
  (check-equal? (face-fg (face-of line0 0)) (rgb 5 6 7))
  (check-equal? (face-fg (face-of line0 1)) (rgb 5 6 7))
  (check-equal? (face-of line0 2) #f)
  (check-equal? (list cr-row cr-col) '(0 4))
  (check-equal? (length all) 1)
  (let-values ([(rows cr cc) (buoy-layout b1)])
    (check-equal? rows '("> hi"))
    (check-equal? (list cr cc) '(0 4))))

(test-case "repl prompt config switches shell/sexp styled prompts"
  (define shell-spec (format-rgb-fg 1 2 3 "S> "))
  (define sexp-spec (format-rgb-fg 4 5 6 "X> "))
  (parameterize
      ([current-prompt-config
        (make-prompt-config #:shell-prompt shell-spec
                            #:sexp-prompt sexp-spec)])
    (define st0 (make-repl-state 24 80 0 0))
    (define-values (st1 _fx) (repl-start st0))
    (define b1 (repl-state-buoy st1))
    (check-equal? (buoy-prompt b1) "S> ")
    (check-equal? (face-fg
                   (face-of (buoy-prompt-line b1) 0))
                  (rgb 1 2 3))
    (define-values (st2 _fx2)
      (repl-handle-event st1 (key-event #\t (mods #t #f #f))))
    (define b2 (repl-state-buoy st2))
    (check-equal? (buoy-prompt b2) "X> ")
    (check-equal? (face-fg
                   (face-of (buoy-prompt-line b2) 0))
                  (rgb 4 5 6))))

(test-case "config/prompt.rkt supplies styled prompts and works with work-path"
  (define shell-line
    (prompt-spec->styled-line
     (prompt-config-shell-prompt user-prompt-config)))
  (define shell-text (styled-line->string shell-line))
  (check-true (string-contains? shell-text "magicsh"))
  (check-true (string-contains? shell-text (work-path)))
  (check-true (and (face-of shell-line 0) #t))
  (define sexp-line
    (prompt-spec->styled-line
     (prompt-config-sexp-prompt user-prompt-config)))
  (check-equal? (styled-line->string sexp-line) "magicsh(sexp)> "))

(test-case "config/builtins.rkt composes the builtin command table"
  (check-true (and (sh:command-table-ref user-builtin-commands "pwd") #t))
  (check-true (and (sh:command-table-ref user-builtin-commands "cd") #t))
  (check-true (and (sh:command-table-ref user-builtin-commands "jobs") #t))
  (check-true (and (sh:command-table-ref user-builtin-commands "ls") #t))
  (check-equal? (sh:command-table-names user-builtin-commands)
                (sh:command-table-names builtin-commands))
  ;; commands+ composition/override semantics are available for customization
  (define override
    (sh:command-lambda "echo" (λ (args in out) (out "custom\n") 0)))
  (define composed
    (sh:commands+ user-builtin-commands
               (sh:make-command-table (list override))))
  (check-equal? (sh:command-table-ref composed "echo") override)
  (check-true (and (sh:command-table-ref composed "pwd") #t)))

(test-case "invalid and multiline prompts are rejected"
  (check-exn exn? (λ () (prompt-spec->styled-line 123)))
  (check-exn exn? (λ () (prompt-spec->styled-line "a\nb")))
  (check-exn exn? (λ () (make-prompt-config #:shell-prompt 42))))
