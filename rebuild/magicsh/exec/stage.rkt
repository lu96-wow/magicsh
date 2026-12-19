#lang racket

;;; rebuild/magicsh/exec/stage.rkt
;;;
;;; Shared stage-execution helpers used by both the sequential fallback
;;; pipeline and the real process pipeline:
;;;   * in-memory byte readers for materialized stage output
;;;   * path resolution relative to runtime-env cwd (never process cwd)
;;;   * redirection-aware stage IO construction
;;;   * temporary prefix-assignment overlay/strip/config updates

(require racket/list
         racket/port
         "../env/config.rkt"
         "../env/runtime.rkt"
         "context.rkt"
         "io.rkt")

(provide
 bytes-reader
 resolve-stage-path
 close-port-silently!
 call-with-stage-io
 apply-temp-assignments
 strip-temp-assignments
 apply-standalone-assignments)

(define (bytes-reader bv)
  (define n (bytes-length bv))
  (define pos 0)
  (λ ()
    (if (>= pos n)
        eof
        (let ([end (min n (+ pos 65536))])
          (begin0 (subbytes bv pos end)
            (set! pos end))))))

(define (resolve-stage-path ctx path)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (if (absolute-path? path) path (path->complete-path path cwd)))

;; Close an input/output port without letting cleanup errors escape.
(define (close-port-silently! p)
  (when (port? p)
    (with-handlers ([exn? void])
      (cond
        [(input-port? p) (close-input-port p)]
        [(output-port? p) (close-output-port p)]))))

;; Build a stage IO by applying expanded redirections left-to-right over base
;; callbacks.  Opened ports are flushed/closed after thunk returns.
(define (call-with-stage-io ctx expanded-redirs
                            base-read base-write base-err top-io thunk)
  (define rfun base-read)
  (define wfun base-write)
  (define efun base-err)
  (define opened '())
  (define stdout-redirected? #f)
  (define redir-applied? #f)
  (define (remember p) (set! opened (cons p opened)) p)
  (for ([r (in-list expanded-redirs)])
    (set! redir-applied? #t)
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (case kind
      [(in)
       (unless (= fd 0) (error 'magicsh "unsupported input fd ~a" fd))
       (define p (remember (open-input-file (resolve-stage-path ctx val))))
       (set! rfun (λ () (read-bytes 65536 p)))]
      [(inout)
       (define-values (pin pout)
         (open-input-output-file (resolve-stage-path ctx val) #:exists 'can-update))
       (remember pin)
       (remember pout)
       (cond
         [(= fd 0) (set! rfun (λ () (read-bytes 65536 pin)))]
         [(= fd 1)
          (set! wfun (λ (v) (io-write-value! pout v)))
          (set! stdout-redirected? #t)]
         [(= fd 2)
          (set! efun (λ (v) (io-write-value! pout v)))]
         [else (error 'magicsh "unsupported inout fd ~a" fd)])]
      [(out append)
       (define p
         (remember
          (open-output-file (resolve-stage-path ctx val)
                            #:exists (if (eq? kind 'append) 'append 'truncate))))
       (define wf (λ (v) (io-write-value! p v)))
       (cond
         [(= fd 1)
          (set! wfun wf)
          (set! stdout-redirected? #t)]
         [(= fd 2) (set! efun wf)]
         [else (error 'magicsh "unsupported output fd ~a" fd)])]
      [(dup)
       (cond
         [(= val -1)
          (cond
            [(= fd 0) (set! rfun (λ () eof))]
            [(= fd 1)
             (set! wfun (λ (v) (void)))
             (set! stdout-redirected? #t)]
            [(= fd 2) (set! efun (λ (v) (void)))]
            [else (error 'magicsh "unsupported fd close ~a" fd)])]
         [(memv val '(0 1 2))
          (define target-fn
            (case val
              [(0) rfun]
              [(1) wfun]
              [(2) efun]))
          (cond
            [(= fd 0) (set! rfun target-fn)]
            [(= fd 1)
             (set! wfun target-fn)
             (set! stdout-redirected? #t)]
            [(= fd 2) (set! efun target-fn)]
            [else (error 'magicsh "unsupported redirection fd ~a" fd)])]
         [else
          (error 'magicsh "unsupported fd dup target ~a" val)])]))
  (define stage-io
    (io rfun wfun efun
        (λ () (io-flush top-io))
        (λ () (void))
        (and (io-terminal? top-io) (not redir-applied?))
        #f #f #f))
  (dynamic-wind
    void
    (λ () (thunk stage-io))
    (λ ()
      (for ([p (in-list opened)])
        (with-handlers ([exn? void])
          (when (output-port? p) (flush-output p))
          (close-port-silently! p)))
      (io-flush top-io))))

;; Apply prefix assignments for a command stage (exported temporarily).
(define (apply-temp-assignments cfg assignments)
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (config-env-set-exported-var cfg (car a) (cdr a))))

;; Restore raw var/export entries for temporary assignments unless the command
;; deliberately changed that variable to another value.
(define (strip-temp-assignments base-cfg after-cfg assignments)
  (for/fold ([cfg after-cfg]) ([a (in-list assignments)])
    (define name (car a))
    (define assigned (cdr a))
    (define current (config-env-var cfg name))
    (cond
      [(equal? current assigned)
       (define base-var (config-env-var-entry base-cfg name))
       (define base-exp (config-env-export-entry base-cfg name))
       (config-env-set-export-raw
        (config-env-set-var-raw cfg name base-var)
        name base-exp)]
      [else cfg])))

(define (apply-standalone-assignments cfg assignments)
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (config-env-set-var cfg (car a) (cdr a))))
