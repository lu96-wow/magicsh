#lang racket

;;; magicsh - pure s-expression command/pipeline specs

(require racket/list
         "../command.rkt")

(provide
 (struct-out sh-redir)
 (struct-out sh-cmd-spec)
 (struct-out sh-pipe-spec)
 (struct-out sh-and-spec)
 (struct-out sh-or-spec)
 (struct-out sh-seq-spec)
 (struct-out sh-invocation-spec)
 sh-spec?
 normalize-spec
 sh-cmd sh-cmd*
 sh-pipe sh-and sh-or sh-seq sh-list)

;; redirection: kind is 'in | 'out | 'append | 'dup
;; target is a path string for in/out/append, or integer fd for dup
(struct sh-redir (kind fd target) #:transparent)

(struct sh-cmd-spec (program args redirs) #:transparent)
;; A direct callable command invocation (from shell/builtins or custom env):
;; command-invocation carries name/args/handler(external program).
(struct sh-invocation-spec (invocation redirs) #:transparent)
(struct sh-pipe-spec (stages) #:transparent)
(struct sh-and-spec (specs) #:transparent)
(struct sh-or-spec (specs) #:transparent)
(struct sh-seq-spec (specs) #:transparent)

(define (sh-spec? x)
  (or (sh-cmd-spec? x) (sh-invocation-spec? x) (sh-pipe-spec? x)
      (sh-and-spec? x) (sh-or-spec? x) (sh-seq-spec? x)
      (command-invocation? x) (command? x) (external-command? x)))

(define (normalize-spec s)
  (cond
    [(sh-invocation-spec? s) s]
    [(or (sh-cmd-spec? s) (sh-pipe-spec? s)
         (sh-and-spec? s) (sh-or-spec? s) (sh-seq-spec? s)) s]
    [(command-invocation? s) (sh-invocation-spec s '())]
    [(or (command? s) (external-command? s))
     (sh-invocation-spec (s) '())]
    [else (error 'magicsh-spec "not a shell spec: ~a" s)]))

(define (arg->string a)
  (cond
    [(string? a) a]
    [(number? a) (number->string a)]
    [(char? a) (string a)]
    [else (format "~a" a)]))

(define (sh-cmd program . args)
  (cond
    [(string? program)
     (sh-cmd-spec program (map arg->string args) '())]
    [(command-invocation? program)
     (unless (null? args)
       (error 'sh-cmd "cannot add args to a command invocation"))
     (sh-invocation-spec program '())]
    [(procedure? program)
     (define inv (apply program (map arg->string args)))
     (unless (command-invocation? inv)
       (error 'sh-cmd "callable program must return a command-invocation, got: ~a" inv))
     (sh-invocation-spec inv '())]
    [else
     (error 'sh-cmd "program must be a string or command lambda, got: ~a" program)]))

(define (sh-cmd* program . args)
  ;; Convenience variant: procedure args are called to produce the string.
  (apply sh-cmd program
         (for/list ([a (in-list args)])
           (if (procedure? a) (a) a))))

(define (sh-pipe . stages)
  (unless (pair? stages)
    (error 'sh-pipe "at least one stage required"))
  (for ([s (in-list stages)])
    (unless (sh-spec? s)
      (error 'sh-pipe "expected shell spec, got: ~a" s)))
  (sh-pipe-spec (map normalize-spec stages)))

(define (sh-and . specs)
  (unless (pair? specs) (error 'sh-and "at least one spec required"))
  (for ([s (in-list specs)])
    (unless (sh-spec? s) (error 'sh-and "expected shell spec, got: ~a" s)))
  (sh-and-spec (map normalize-spec specs)))

(define (sh-or . specs)
  (unless (pair? specs) (error 'sh-or "at least one spec required"))
  (for ([s (in-list specs)])
    (unless (sh-spec? s) (error 'sh-or "expected shell spec, got: ~a" s)))
  (sh-or-spec (map normalize-spec specs)))

(define (sh-seq . specs)
  (unless (pair? specs) (error 'sh-seq "at least one spec required"))
  (for ([s (in-list specs)])
    (unless (sh-spec? s) (error 'sh-seq "expected shell spec, got: ~a" s)))
  (sh-seq-spec (map normalize-spec specs)))

(define sh-list sh-seq)
