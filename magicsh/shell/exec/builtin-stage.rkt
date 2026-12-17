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
                           base-input-port capture?)
  (define rfun base-read)
  (define wfun base-write)
  (define efun base-err)
  (define opened '())
  (define out-redirected? #f)
  (define cap (and capture? (open-output-string)))
  (when cap
    (set! wfun (λ (v) (io-write-value! cap v))))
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
       (define target-fn
         (case val
           [(0) rfun]
           [(1) wfun]
           [(2) efun]
           [else (error 'magicsh "unsupported fd dup target ~a" val)]))
       (cond
         [(= fd 0)
          (unless (= val 0)
            (error 'magicsh "unsupported input dup target ~a" val))]
         [(= fd 1)
          (when (= val 0) (error 'magicsh "unsupported output dup target 0"))
          (set! wfun target-fn)
          (set! out-redirected? #t)]
         [(= fd 2)
          (when (= val 0) (error 'magicsh "unsupported error dup target 0"))
          (set! efun target-fn)]
         [else (error 'magicsh "unsupported output fd ~a" fd)])]))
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
             (not out-redirected?)
             (string->bytes/utf-8 (get-output-string cap))))
      (cleanup!)
      (list st* status captured)))
  (values (list-ref outcome 0)
          (list-ref outcome 1)
          out-redirected?
          (and capture? (not out-redirected?)
               (list-ref outcome 2))))
