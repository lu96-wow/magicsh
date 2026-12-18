#lang racket

;;; magicsh - in-process builtin stage with composed IO and redirections

(require racket/list
         racket/string
         racket/port
         "../io.rkt"
         "../state.rkt"
         "resolve.rkt"
         "fd-bridge.rkt")

(provide run-builtin-stage)

(define (run-builtin-stage handler args redirs st top-io
                           base-read base-write base-err
                           base-input-port capture?
                           [pipe-stderr? #f])
  (define rfun base-read)
  (define wfun base-write)
  (define efun base-err)
  (define opened '())
  (define out-redirected? #f)
  (define cap (and capture? (open-output-string)))
  (when cap
    (set! wfun (λ (v) (io-write-value! cap v))))
  ;; |& : stderr follows the same output channel as stdout (captured to the
  ;; next pipeline stage); explicit redirections later may override this.
  (when (and cap pipe-stderr?)
    (set! efun (λ (v) (io-write-value! cap v))))
  (define (open-port! p) (set! opened (cons p opened)) p)
  (for ([r (in-list redirs)])
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (case kind
      [(in)
       (unless (= fd 0) (error 'magicsh "unsupported input fd ~a" fd))
       (define p (open-port!
                  (open-input-file
                   (resolve-arg-path (shell-state-cwd st) val))))
       (set! rfun (read-fd-port-reader p))]
      [(inout)
       (define-values (pin pout)
         (open-input-output-file
          (resolve-arg-path (shell-state-cwd st) val)
          #:exists 'can-update))
       (open-port! pin)
       (open-port! pout)
       (cond
         [(= fd 0) (set! rfun (read-fd-port-reader pin))]
         [(= fd 1)
          (set! wfun (λ (v) (io-write-value! pout v)))
          (set! out-redirected? #t)]
         [(= fd 2)
          (set! efun (λ (v) (io-write-value! pout v)))]
         [else (error 'magicsh "unsupported inout fd ~a" fd)])]
      [(out append)
       (define p (open-port!
                  (open-output-file
                   (resolve-arg-path (shell-state-cwd st) val)
                   #:exists (if (eq? kind 'append) 'append 'truncate))))
       (define wf (λ (v) (io-write-value! p v)))
       (cond
         [(= fd 1) (set! wfun wf) (set! out-redirected? #t)]
         [(= fd 2) (set! efun wf)]
         [else (error 'magicsh "unsupported output fd ~a" fd)])]
      [(dup)
       (cond
         [(= val -1)
          (cond
            [(= fd 0) (set! rfun (λ () eof))]
            [(= fd 1)
             (set! wfun (λ (v) (void)))
             (set! out-redirected? #t)]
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
             (set! out-redirected? #t)]
            [(= fd 2) (set! efun target-fn)]
            [else (error 'magicsh "unsupported redirection fd ~a" fd)])]
         [else
          (error 'magicsh "unsupported fd dup target ~a" val)])]))
  (define stage-io
    (io rfun wfun efun
        (λ () (io-flush top-io))
        (λ () (void))
        (and (io-terminal? top-io) (not out-redirected?))))
  (define (cleanup!)
    (when base-input-port
      (drain-input-port! base-input-port)
      (close-port/noerr base-input-port))
    (for ([p (in-list opened)])
      (with-handlers ([exn? void])
        (when (output-port? p) (flush-output p))
        (close-port/noerr p)))
    (close-port/noerr cap))
  (define outcome
    (with-handlers ([exn? (λ (e) (cleanup!) (raise e))])
      (define-values (st* status) (handler args st stage-io))
      (io-flush top-io)
      (define captured
        (and cap
             (or (not out-redirected?) pipe-stderr?)
             (string->bytes/utf-8 (get-output-string cap))))
      (cleanup!)
      (list st* status captured)))
  (define reported-redirected?
    (and out-redirected? (not pipe-stderr?)))
  (values (list-ref outcome 0)
          (list-ref outcome 1)
          reported-redirected?
          (and capture? (or (not out-redirected?) pipe-stderr?)
               (list-ref outcome 2))))
