#lang racket

;;; magicsh/exec/fd-utils.rkt
;;;
;;; Shared OS fd/pump helpers for process pipelines and shell worker jobs:
;;;   * snapshot shell fd-table sources before posix_spawn file actions
;;;   * apply shell fd-table entries as posix_spawn file actions
;;;   * bridge OS fds to/from the shell IO capability with explicit threads

(require racket/list
         racket/port
         "../env/fd.rkt"
         "../os/process-ops.rkt"
         "../os/linux/fd.rkt"
         "io.rkt")

(provide
 snapshot-fd-table-sources
 add-fd-table-actions!
 write-fd-thread!
 pump-fd-to-io
 pump-io-to-fd)

(define (write-fd-thread! ops fd bytes)
  (define fd->port (process-ops-fd->port ops))
  (define close-fd! (process-ops-close-fd! ops))
  (thread
   (λ ()
     (with-handlers ([exn? (λ (e) (void))])
       (define p (fd->port fd '(write)))
       (write-bytes bytes p)
       (flush-output p)
       (close-output-port p))
     (with-handlers ([exn? (λ (e) (void))])
       (close-fd! fd)))))

(define (pump-fd-to-io ops fd write-fn)
  (define fd->port (process-ops-fd->port ops))
  (thread
   (λ ()
     (with-handlers ([exn? (λ (e) (void))])
       (define p (fd->port fd '(read)))
       (let loop ()
         (define b (read-bytes 65536 p))
         (unless (eof-object? b)
           (with-handlers ([exn? (λ (e) (void))]) (write-fn b))
           (loop)))
       (close-input-port p)))))

(define (pump-io-to-fd io ops fd)
  (define fd->port (process-ops-fd->port ops))
  (thread
   (λ ()
     (with-handlers ([exn? (λ (e) (void))])
       (define p (fd->port fd '(write)))
       (let loop ()
         (define b (io-read io))
         (unless (eof-object? b)
           (write-bytes b p)
           (loop)))
       (flush-output p)
       (close-output-port p)))))

;; Snapshot OS descriptors referenced by shell fd-table entries to high
;; CLOEXEC temp fds before building posix_spawn file actions.  This prevents
;; a target dup2/close action from clobbering a source fd used by a later
;; action.  Returns (values osfd->temp-fd temp-fds); caller closes temp-fds
;; after spawn (the child closes them at exec via CLOEXEC).
(define (snapshot-fd-table-sources table)
  (define max-target (apply max 10 (append '(0 1 2) (hash-keys table))))
  (define min-temp (add1 max-target))
  (define temp-map (make-hash))
  (define temp-fds '())
  (for ([(fd e) (in-hash table)])
    (when (eq? (fd-entry-kind e) 'open)
      (define osfd (fd-entry-os-fd e))
      (when (and osfd (not (hash-has-key? temp-map osfd)))
        (define temp (dup-fd-from osfd min-temp))
        (hash-set! temp-map osfd temp)
        (set! temp-fds (cons temp temp-fds)))))
  (values temp-map temp-fds))

(define (add-fd-table-actions! ops fa table temp-map)
  ;; Apply shell fd table entries to the child after stdio bridges and before
  ;; command-local redirections (which override them in order).
  (define adddup2! (process-ops-fa-adddup2! ops))
  (define addclose! (process-ops-fa-addclose! ops))
  (define entries
    (sort (hash->list table) < #:key car))
  (define (entry-kind p) (fd-entry-kind (cdr p)))
  ;; base dups first so they observe the original child stdio fds.
  (for ([p (in-list entries)]
        #:when (eq? (entry-kind p) 'base))
    (adddup2! fa (fd-entry-target (cdr p)) (car p)))
  (for ([p (in-list entries)]
        #:unless (eq? (entry-kind p) 'base))
    (define fd (car p))
    (define e (cdr p))
    (case (entry-kind p)
      [(closed) (addclose! fa fd)]
      [(open)
       (define osfd (fd-entry-os-fd e))
       (when osfd
         (adddup2! fa (hash-ref temp-map osfd osfd) fd))]
      [else (void)])))
