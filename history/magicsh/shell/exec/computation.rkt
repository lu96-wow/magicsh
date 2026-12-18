#lang racket

;;; magicsh - first-class shell computations over an explicit context
;;;
;;; A computation is callable as (comp ctx) and returns (values ctx' status).
;;; sh-bind is only a macro over explicit lambda/application; all control flow
;;; remains Racket's own if/let/recursion.

(require racket/string
         "../state.rkt"
         "../io.rkt"
         "../context.rkt"
         "../syntax/ast.rkt"
         "expand.rkt"
         "builtin-stage.rkt")

(provide
 (struct-out sh-comp)
 make-comp run-comp
 sh-bind
 comp-seq comp-and comp-or comp-negate comp-subshell
 comp-with-redirs
 comp->ast comp-description)

(struct sh-comp (proc ast description)
  #:transparent
  #:property prop:procedure
  (λ (self ctx) ((sh-comp-proc self) ctx)))

(define (make-comp proc [ast #f] [description ""])
  (sh-comp proc ast description))

(define (run-comp comp ctx)
  (cond
    [(sh-comp? comp) (comp ctx)]
    [(procedure? comp) (comp ctx)]
    [else (error 'run-comp "not a shell computation: ~a" comp)]))

(define (comp->ast comp)
  (and (sh-comp? comp) (sh-comp-ast comp)))

(define (comp-description comp)
  (and (sh-comp? comp) (sh-comp-description comp)))

;; Explicit bind sugar: run comp, pass its status to fn to obtain the next
;; computation, then run that with the updated context.
(define-syntax (sh-bind stx)
  (syntax-case stx ()
    [(_ comp fn)
     #'(make-comp
        (λ (ctx)
          (define-values (ctx* status) (run-comp comp ctx))
          (run-comp (fn status) ctx*))
        #f
        "sh-bind")]))

(define (comp-seq . comps)
  (make-comp
   (λ (ctx)
     (let loop ([comps comps] [ctx ctx] [status (shell-state-status (sh-ctx-state ctx))])
       (cond
         [(null? comps) (values ctx status)]
         [else
          (define-values (ctx* status*)
            (run-comp (car comps) ctx))
          (loop (cdr comps) ctx* status*)])))
   #f
   (string-join (map (λ (c) (or (comp-description c) "?")) comps) "; ")))

(define (comp-and . comps)
  (make-comp
   (λ (ctx)
     (let loop ([comps comps] [ctx ctx] [status (shell-state-status (sh-ctx-state ctx))])
       (cond
         [(null? comps) (values ctx status)]
         [else
          (define-values (ctx* status*) (run-comp (car comps) ctx))
          (if (zero? status*)
              (loop (cdr comps) ctx* status*)
              (values ctx* status*))])))
   #f
   (string-join (map (λ (c) (or (comp-description c) "?")) comps) " && ")))

(define (comp-or . comps)
  (make-comp
   (λ (ctx)
     (let loop ([comps comps] [ctx ctx] [status (shell-state-status (sh-ctx-state ctx))])
       (cond
         [(null? comps) (values ctx status)]
         [else
          (define-values (ctx* status*) (run-comp (car comps) ctx))
          (if (zero? status*)
              (values ctx* status*)
              (loop (cdr comps) ctx* status*))])))
   #f
   (string-join (map (λ (c) (or (comp-description c) "?")) comps) " || ")))

(define (comp-negate comp)
  (make-comp
   (λ (ctx)
     (define-values (ctx* status) (run-comp comp ctx))
     (define inverted (if (zero? status) 1 0))
     (define st* (shell-state-with-status (sh-ctx-state ctx*) inverted))
     (values (sh-ctx-with-state ctx* st*) inverted))
   #f
   (format "! ~a" (or (comp-description comp) "?"))))

(define (comp-subshell comp)
  (make-comp
   (λ (ctx)
     (define-values (ctx* status) (run-comp comp ctx))
     (define outer-state (sh-ctx-state ctx))
     ;; Discard env/cwd/args/functions changes; keep the resulting status.
     (define restored-state (shell-state-with-status outer-state status))
     (values (sh-ctx-with-state ctx* restored-state) status))
   #f
   (format "( ~a )" (or (comp-description comp) "?"))))

(define (comp-with-redirs comp redirs)
  (if (null? redirs)
      comp
      (make-comp
       (λ (ctx)
         (define st0 (sh-ctx-state ctx))
         (define top-io (sh-ctx-io ctx))
         (define expanded (expand-redirs redirs st0))
         (define-values (st* status _redirected? _captured)
           (run-builtin-stage
            (λ (args st io)
              (define subctx (sh-ctx st io
                                     (sh-ctx-runtime ctx)
                                     (sh-ctx-commands ctx)))
              (define-values (ctx* status*)
                (run-comp comp subctx))
              (values (sh-ctx-state ctx*) status*))
            '()
            expanded
            st0
            top-io
            (λ () (io-read top-io))
            (λ (v) (io-write top-io v))
            (λ (v) (io-write-err top-io v))
            #f
            #f))
         (define st** (shell-state-with-status st* status))
         (values (sh-ctx-with-state ctx st**) status))
       #f
       (format "~a (redirs)" (or (comp-description comp) "?")))))
