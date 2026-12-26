#lang racket

;;; magicsh/exec/computation.rkt
;;;
;;; A shell computation is a value that accepts sh-ctx and returns
;;; (values ctx' status).  Control flow is ordinary Racket; combinators are
;;; explicit values so definitions can be stored as data and compiled later.

(require racket/string
         "../env/config.rkt"
         "../posix/state.rkt"
         "../posix/traps.rkt"
         "../os/signals.rkt"
         "../os/linux/signal.rkt"
         "context.rkt"
         "io.rkt"
         "control.rkt"
         "subshell.rkt"
         "stage.rkt"
         "signal-trap.rkt")

(provide
 (struct-out sh-comp)
 make-comp normalize-comp run-comp
 racket-command-comp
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

;; Lift a zero-argument Racket thunk into a shell computation.  This is the
;; adapter behind define-sh-lambda: the thunk runs with ordinary Racket
;; semantics and its return value is interpreted as a command result:
;;
;;   sh-comp / procedure      -> run as a computation (full sh-ctx escape hatch)
;;   exact-integer            -> exit status, no output
;;   boolean                  -> #t => status 0, #f => status 1
;;   string / bytes / char    -> written to stdout as-is, status 0
;;   void                     -> status 0, no output
;;   (values status output)   -> status is integer/boolean; output written as-is
;;   (values sh-ctx status)   -> direct context/status result
;;
;; Note: output is written through the command's io capability, not ambient
;; Racket ports.  Use an explicit output value (or return a sh-comp) instead
;; of display/printf inside a lifted function.
(define (racket-command-comp thunk [description "racket command"])
  (unless (and (procedure? thunk) (procedure-arity-includes? thunk 0))
    (error 'racket-command-comp
           "expected a zero-argument procedure, got: ~s" thunk))
  (unless (string? description)
    (error 'racket-command-comp
           "description must be a string, got: ~s" description))
  (make-comp
   (λ (ctx)
     (define results (call-with-values thunk list))
     (racket-results->ctx/status ctx results))
   description))

(define (racket-status-value v)
  (cond
    [(exact-integer? v) v]
    [(eq? v #t) 0]
    [(eq? v #f) 1]
    [else
     (error 'racket-command-comp
            "status must be an exact integer or boolean, got: ~s" v)]))

(define (racket-output! ctx v)
  (cond
    [(void? v) (void)]
    [(or (string? v) (bytes? v) (char? v))
     (io-write (sh-ctx-io ctx) v)]
    [else
     (error 'racket-command-comp
            "output must be string, bytes, char, or void, got: ~s" v)]))

(define (racket-results->ctx/status ctx results)
  (define count (length results))
  (cond
    [(zero? count) (values ctx 0)]
    [(= count 1)
     (define v (car results))
     (cond
       [(sh-comp? v) (run-comp v ctx)]
       [(procedure? v)
        (unless (procedure-arity-includes? v 1)
          (error 'racket-command-comp
                 "returned procedure must accept one sh-ctx argument, got: ~s"
                 v))
        (run-comp v ctx)]
       [(void? v) (values ctx 0)]
       [(boolean? v) (values ctx (if v 0 1))]
       [(exact-integer? v) (values ctx v)]
       [(or (string? v) (bytes? v) (char? v))
        (io-write (sh-ctx-io ctx) v)
        (values ctx 0)]
       [else
        (error 'racket-command-comp
               "unsupported command result: ~s (expected sh-comp, exact integer, boolean, string/bytes/char, void, or (values status output))"
               v)])]
    [(= count 2)
     (define a (car results))
     (define b (cadr results))
     (cond
       [(sh-ctx? a)
        (unless (exact-integer? b)
          (error 'racket-command-comp
                 "second value with sh-ctx must be an exact integer status, got: ~s"
                 b))
        (values a b)]
       [(or (exact-integer? a) (boolean? a))
        (racket-output! ctx b)
        (values ctx (racket-status-value a))]
       [else
        (error 'racket-command-comp
               "unsupported two-value command result: ~s" results)])]
    [else
     (error 'racket-command-comp
            "unsupported number of command result values: ~a" count)]))

;; Every computation boundary is a signal safe point: dynamic trap/inbox/child
;; disposition registers are bound from the current ctx, then queued (and, when
;; traps are active, freshly polled) signal events are dispatched after the
;; computation returns with its status visible as $?.
(define (run-comp comp ctx)
  (define c (normalize-comp comp))
  (define rt (sh-ctx-runtime ctx))
  (define traps (runtime-env-traps rt))
  (define inbox (box '()))
  (parameterize ([current-trap-table traps]
                 [current-signal-inbox inbox]
                 [current-child-ignored-signals
                  (trap-ignored-signal-numbers traps)])
    (define-values (ctx0 status0)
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
    (unless (exact-integer? status0)
      (error 'run-comp
             "computation must return an integer status, got: ~s"
             status0))
    (define ctx-status (sh-ctx-with-status ctx0 status0))
    (define ctx-trapped (run-pending-signal-traps ctx-status))
    (values ctx-trapped status0)))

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

;; Subshell: discard config/runtime changes made inside, keep status/effects
;; (and the shared job-runtime register) through the one isolation helper.
(define (comp-subshell comp)
  (define c (normalize-comp comp))
  (make-comp
   (λ (ctx)
     (define-values (ctx* status)
       (parameterize ([current-subshell-depth (add1 (current-subshell-depth))])
         (run-subshell-body ctx (λ (entry) (run-comp c entry)))))
     (values (sh-ctx-restore-isolated ctx ctx* status) status))
   (format "( ~a )" (comp-description c))))

;; Pipeline combinator: connect computations left-to-right, feeding each
;; stage's captured stdout bytes into the next stage's stdin.  Stages run
;; sequentially (materialized bytes, like the non-process-ops pipeline
;; fallback); stderr always goes to the outer error channel and the pipeline
;; status is the last stage's status.  Arbitrary computations/stages receive a
;; non-terminal IO so external commands cannot bypass the pipe by inheriting
;; the tty.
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
                    [else (bytes-reader (or prev-bytes #""))]))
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
                     (close-port-silently! capture)
                     b]))
                (loop (cdr remaining) (add1 index) next-bytes ctx-next)])))
         (values ctx-final status)))
     (make-comp run-pipe (combine-description cs " | "))]))
