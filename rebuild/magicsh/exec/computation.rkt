#lang racket

;;; rebuild/magicsh/exec/computation.rkt
;;;
;;; A shell computation is a value that accepts sh-ctx and returns
;;; (values ctx' status).  Control flow is ordinary Racket; combinators are
;;; explicit values so definitions can be stored as data and compiled later.

(require racket/string
         "context.rkt")

(provide
 (struct-out sh-comp)
 make-comp normalize-comp run-comp
 sh-bind
 comp-seq comp-and comp-or comp-negate comp-subshell
 comp-description)

(struct sh-comp (proc description)
  #:transparent
  #:property prop:procedure
  (λ (self ctx) ((sh-comp-proc self) ctx)))

(define (make-comp proc [description ""])
  (unless (procedure? proc)
    (error 'make-comp "expected procedure, got: ~s" proc))
  (sh-comp proc description))

(define (normalize-comp spec)
  (cond
    [(sh-comp? spec) spec]
    [(procedure? spec)
     ;; Tolerate computations instantiated in a separate Racket namespace:
     ;; prop:procedure structs are procedure? too.
     (make-comp spec "computation")]
    [else
     (error 'normalize-comp "not a shell computation: ~s" spec)]))

(define (run-comp comp ctx)
  (define c (normalize-comp comp))
  (define-values (ctx* status)
    ((sh-comp-proc c) ctx))
  (unless (exact-integer? status)
    (error 'run-comp "computation must return an integer status, got: ~s" status))
  (values (sh-ctx-with-status ctx* status) status))

(define (comp-description spec)
  (define c (normalize-comp spec))
  (define d (sh-comp-description c))
  (if (and (string? d) (positive? (string-length d))) d "computation"))

(define-syntax (sh-bind stx)
  (syntax-case stx ()
    [(_ comp fn)
     #'(make-comp
        (λ (ctx)
          (define-values (ctx* status) (run-comp comp ctx))
          (run-comp (fn status) ctx*))
        "sh-bind")]))

(define (combine-description comps sep)
  (string-join (map comp-description comps) sep))

(define (comp-seq . comps)
  (make-comp
   (λ (ctx)
     (let loop ([remaining comps] [ctx ctx] [status (sh-ctx-status ctx)])
       (cond
         [(null? remaining) (values ctx status)]
         [else
          (define-values (ctx* status*)
            (run-comp (car remaining) ctx))
          (loop (cdr remaining) ctx* status*)])))
   (combine-description comps "; ")))

(define (comp-and . comps)
  (make-comp
   (λ (ctx)
     (let loop ([remaining comps] [ctx ctx] [status (sh-ctx-status ctx)])
       (cond
         [(null? remaining) (values ctx status)]
         [else
          (define-values (ctx* status*)
            (run-comp (car remaining) ctx))
          (if (zero? status*)
              (loop (cdr remaining) ctx* status*)
              (values ctx* status*))])))
   (combine-description comps " && ")))

(define (comp-or . comps)
  (make-comp
   (λ (ctx)
     (let loop ([remaining comps] [ctx ctx] [status (sh-ctx-status ctx)])
       (cond
         [(null? remaining) (values ctx status)]
         [else
          (define-values (ctx* status*)
            (run-comp (car remaining) ctx))
          (if (zero? status*)
              (values ctx* status*)
              (loop (cdr remaining) ctx* status*))])))
   (combine-description comps " || ")))

(define (comp-negate comp)
  (define c (normalize-comp comp))
  (make-comp
   (λ (ctx)
     (define-values (ctx* status) (run-comp c ctx))
     (values ctx* (if (zero? status) 1 0)))
   (format "! ~a" (comp-description c))))

;; Subshell: discard config/runtime changes made inside, keep status/effects.
(define (comp-subshell comp)
  (define c (normalize-comp comp))
  (make-comp
   (λ (ctx)
     (define-values (ctx* status) (run-comp c ctx))
     (define restored
       (struct-copy sh-ctx ctx*
                    [config (sh-ctx-config ctx)]
                    [runtime (sh-ctx-runtime ctx)]))
     (values restored status))
   (format "( ~a )" (comp-description c))))
