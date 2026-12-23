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
         "../env/fd.rkt"
         "../posix/options.rkt"
         "assign.rkt"
         "context.rkt"
         "io.rkt"
         "../syntax/word-expand.rkt")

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
;; callbacks and the shell fd table.  Supports arbitrary fd redirections and
;; preserves ports retained by persistent `exec` redirections in the returned
;; context.
(define (call-with-stage-io ctx expanded-redirs
                            base-read base-write base-err top-io thunk
                            #:read-buffer [shared-read-buf #f])
  (define read-buf (or shared-read-buf (io-new-read-buffer)))
  (define umask (runtime-env-umask (sh-ctx-runtime ctx)))
  (define file-mode (bitwise-and #o666 (bitwise-not umask)))
  (define table
    (make-hash
     (hash->list
      (merge-fd-tables (runtime-env-fd-table (sh-ctx-runtime ctx))
                       (io-fds top-io)))))
  (define rfun base-read)
  (define wfun base-write)
  (define efun base-err)
  (define opened '())
  (define redir-applied? #f)
  (define result #f)
  (define (remember p) (set! opened (cons p opened)) p)
  (define (base-read-fn fd)
    (if (= fd 0) base-read
        (error 'magicsh "fd ~a is not open for reading" fd)))
  (define (base-write-fn fd)
    (cond
      [(= fd 1) base-write]
      [(= fd 2) base-err]
      [else (error 'magicsh "fd ~a is not open for writing" fd)]))
  (define (entry-read-fn e)
    (case (fd-entry-kind e)
      [(open) (fd-entry-read-fn e)]
      [(base) (base-read-fn (fd-entry-target e))]
      [(closed) (λ () eof)]))
  (define (entry-write-fn e)
    (case (fd-entry-kind e)
      [(open) (fd-entry-write-fn e)]
      [(base) (base-write-fn (fd-entry-target e))]
      [(closed) (λ (_v) (void))]))
  (define (install-entry! fd e)
    (hash-set! table fd e)
    (cond
      [(= fd 0)
       (set! read-buf (io-new-read-buffer))
       (set! rfun (or (entry-read-fn e)
                      (error 'magicsh "fd 0 redirection is not readable")))]
      [(= fd 1)
       (set! wfun (or (entry-write-fn e)
                      (error 'magicsh "fd 1 redirection is not writable")))]
      [(= fd 2)
       (set! efun (or (entry-write-fn e)
                      (error 'magicsh "fd 2 redirection is not writable")))]
      [else (void)]))
  ;; Apply persistent fd table entries for the standard streams first.
  (for ([fd (in-list '(0 1 2))])
    (define e (hash-ref table fd #f))
    (when e
      (cond
        [(= fd 0)
         ;; Inherited open fd0 shares the parent's read-ahead buffer (passed
         ;; via #:read-buffer); do not reset it here or buffered lines are
         ;; lost between nested stages/loop iterations.
         (set! rfun (or (entry-read-fn e)
                        (error 'magicsh "fd 0 is not readable")))]
        [(= fd 1)
         (set! wfun (or (entry-write-fn e)
                        (error 'magicsh "fd 1 is not writable")))]
        [(= fd 2)
         (set! efun (or (entry-write-fn e)
                        (error 'magicsh "fd 2 is not writable")))])))
  (for ([r (in-list expanded-redirs)])
    (set! redir-applied? #t)
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (case kind
      [(in)
       (define p (remember (open-input-file (resolve-stage-path ctx val))))
       (install-entry! fd
                       (fd-open-entry p #f
                                      (λ () (read-bytes 65536 p))
                                      #f))]
      [(inout)
       (define-values (pin pout)
         (open-input-output-file (resolve-stage-path ctx val)
                                 #:exists 'can-update
                                 #:permissions file-mode))
       (remember pin)
       (remember pout)
       (install-entry! fd
                       (fd-open-entry pin pout
                                      (λ () (read-bytes 65536 pin))
                                      (λ (v) (io-write-value! pout v))))]
      [(out clobber append)
       (define path (resolve-stage-path ctx val))
       (when (and (eq? kind 'out)
                  (shell-option-enabled? (sh-ctx-runtime ctx) 'noclobber)
                  (file-exists? path)
                  (not (directory-exists? path)))
         (raise-expansion-error!
          (format "cannot overwrite existing file: ~a" val) 1))
       (define p
         (remember
          (open-output-file path
                            #:exists (if (eq? kind 'append) 'append 'truncate)
                            #:permissions file-mode)))
       (install-entry! fd
                       (fd-open-entry #f p
                                      #f
                                      (λ (v) (io-write-value! p v))))]
      [(heredoc)
       (install-entry! fd
                       (fd-open-entry #f #f
                                      (bytes-reader (string->bytes/utf-8 val))
                                      #f))]
      [(dup)
       (cond
         [(= val -1)
          (install-entry! fd fd-closed-entry)]
         [else
          (define target-entry (hash-ref table val #f))
          (define e
            (cond
              [target-entry target-entry]
              [(memv val '(0 1 2)) (fd-base-entry val)]
              [else (error 'magicsh "bad fd ~a" val)]))
          (install-entry! fd e)])]))
  (define stage-io
    (io rfun wfun efun
        (λ () (io-flush top-io))
        (λ () (void))
        (and (io-terminal? top-io) (not redir-applied?))
        (io-in-port top-io) (io-out-port top-io) (io-err-port top-io)
        (make-immutable-hash (hash->list table))
        read-buf))
  (dynamic-wind
    void
    (λ ()
      (define values*
        (call-with-values (λ () (thunk stage-io)) list))
      (set! result values*)
      (apply values values*))
    (λ ()
      (define retained-table
        (if (and (pair? result) (sh-ctx? (car result)))
            (runtime-env-fd-table (sh-ctx-runtime (car result)))
            (hash)))
      (define retained (fd-table-retained-ports retained-table))
      (for ([p (in-list opened)])
        (with-handlers ([exn? void])
          (when (output-port? p) (flush-output p))
          (unless (memq p retained)
            (close-port-silently! p))))
      (for ([p (in-list retained)])
        (with-handlers ([exn? void])
          (when (output-port? p) (flush-output p))))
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

(define (apply-standalone-assignments cfg rt assignments)
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (assign-var cfg rt (car a) (cdr a))))
