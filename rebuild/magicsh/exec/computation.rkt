#lang racket

;;; rebuild/magicsh/exec/computation.rkt
;;;
;;; A shell computation is a value that accepts sh-ctx and returns
;;; (values ctx' status).  Control flow is ordinary Racket; combinators are
;;; explicit values so definitions can be stored as data and compiled later.

(require racket/string
         "../env/config.rkt"
         "context.rkt"
         "io.rkt"
         "control.rkt")

(provide
 (struct-out sh-comp)
 make-comp normalize-comp run-comp
 sh-bind
 comp-seq comp-and comp-or comp-negate comp-subshell comp-pipe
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
    (with-handlers
        ([readonly-error?
          (λ (e)
            (io-write-err (sh-ctx-io ctx)
                          (format "magicsh: ~a\n" (exn-message e)))
            (raise (shell-exit (exn-message e)
                               (current-continuation-marks)
                               2
                               ctx)))])
      ((sh-comp-proc c) ctx)))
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
     ;; A negated pipeline is exempt from `set -e`; suppress errexit inside
     ;; the negated computation as well.
     (define-values (ctx* status)
       (parameterize ([current-errexit-suppressed? #t])
         (run-comp c ctx)))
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

;; Pipeline combinator: connect computations left-to-right, feeding each
;; stage's captured stdout bytes into the next stage's stdin.  Stages run
;; sequentially (materialized bytes, like the non-process-ops pipeline
;; fallback); stderr always goes to the outer error channel and the pipeline
;; status is the last stage's status.  Arbitrary computations/stages receive a
;; non-terminal IO so external commands cannot bypass the pipe by inheriting
;; the tty.
(define (pipe-bytes-reader bv)
  (define n (bytes-length bv))
  (define pos 0)
  (λ ()
    (if (>= pos n)
        eof
        (let ([end (min n (+ pos 65536))])
          (begin0 (subbytes bv pos end)
            (set! pos end))))))

(define (comp-pipe . comps)
  (when (null? comps)
    (error 'comp-pipe "at least one computation is required"))
  (define cs (map normalize-comp comps))
  (cond
    [(null? (cdr cs)) (car cs)]
    [else
     (define run-pipe
       (λ (ctx)
         (define top-io (sh-ctx-io ctx))
         (define-values (ctx-final status)
           (let loop ([remaining cs] [index 0] [prev-bytes #f] [ctx ctx])
             (cond
               [(null? remaining)
                (values ctx (sh-ctx-status ctx))]
               [else
                (define comp (car remaining))
                (define last? (null? (cdr remaining)))
                (define capture (and (not last?) (open-output-string)))
                (define stage-read
                  (cond
                    [(zero? index) (λ () (io-read top-io))]
                    [else (pipe-bytes-reader (or prev-bytes #""))]))
                (define stage-write
                  (if last?
                      (λ (v) (io-write top-io v))
                      (λ (v) (io-write-value! capture v))))
                (define stage-err (λ (v) (io-write-err top-io v)))
                (define stage-io
                  (io stage-read stage-write stage-err
                      (λ () (io-flush top-io))
                      (λ () (void))
                      #f #f #f #f
                      (io-fds top-io)
                      (if (zero? index)
                          (io-read-buffer top-io)
                          (io-new-read-buffer))))
                (define-values (ctx* _status*)
                  (run-comp comp (sh-ctx-with-io ctx stage-io)))
                (define ctx-next (sh-ctx-with-io ctx* top-io))
                (define next-bytes
                  (cond
                    [(not capture) #f]
                    [else
                     (define b
                       (string->bytes/utf-8 (get-output-string capture)))
                     (with-handlers ([exn? void])
                       (close-output-port capture))
                     b]))
                (loop (cdr remaining) (add1 index) next-bytes ctx-next)])))
         (values ctx-final status)))
     (make-comp run-pipe (combine-description cs " | "))]))
