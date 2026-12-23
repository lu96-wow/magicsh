#lang racket

;;; rebuild/magicsh/env/fd.rkt
;;;
;;; Shell-level file descriptor table entries stored in
;;; runtime-env.shell-state.fd-table.  Runtime state only (never snapshotted);
;;; entries may reference live Racket
;;; ports or OS file descriptors.  Builtins/compounds resolve 0/1/2 via these
;;; entries; external process spawning propagates open/dup/closed entries as
;;; posix_spawn/file-descriptor actions.

(require ffi/unsafe/port
         "runtime.rkt"
         "shell-state.rkt")

(provide
 (struct-out fd-entry)
 fd-open-entry
 fd-base-entry
 fd-closed-entry
 fd-closed?
 fd-entry-ports
 fd-entry-os-fd
 runtime-env-fd-table
 runtime-env-with-fd-table
 merge-fd-tables
 fd-table-retained-ports)

;; kind:
;;   'open   : in-port/out-port and read-fn/write-fn are usable
;;   'base   : duplicate of the original base stream target-fd (0/1/2)
;;   'closed : fd explicitly closed
(struct fd-entry (kind target in-port out-port read-fn write-fn) #:transparent)

(define (fd-open-entry in-port out-port read-fn write-fn)
  (fd-entry 'open #f in-port out-port read-fn write-fn))

(define (fd-base-entry target)
  (fd-entry 'base target #f #f #f #f))

(define fd-closed-entry
  (fd-entry 'closed #f #f #f #f #f))

(define (fd-closed? e)
  (and (fd-entry? e) (eq? (fd-entry-kind e) 'closed)))

(define (fd-entry-ports e)
  (if (fd-entry? e)
      (filter port? (list (fd-entry-in-port e) (fd-entry-out-port e)))
      '()))

(define (fd-entry-os-fd e)
  ;; Return the underlying OS fd for a live file/pipe port, or #f for
  ;; string/memory ports.
  (and (fd-entry? e)
       (eq? (fd-entry-kind e) 'open)
       (let loop ([ps (fd-entry-ports e)])
         (cond
           [(null? ps) #f]
           [else
            (define fd
              (with-handlers ([exn? (λ (_e) #f)])
                (unsafe-port->file-descriptor (car ps))))
            (if fd fd (loop (cdr ps)))]))))

(define (runtime-env-fd-table rt)
  (shell-state-fd-table (runtime-env-shell-state rt)))

(define (runtime-env-with-fd-table rt table)
  (unless (hash? table)
    (error 'runtime-env-with-fd-table "expected hash, got: ~s" table))
  (runtime-env-with-shell-state
   rt
   (shell-state-with-fd-table (runtime-env-shell-state rt) table)))

(define (merge-fd-tables base overlay)
  (for/fold ([acc base]) ([(fd e) (in-hash overlay)])
    (hash-set acc fd e)))

(define (fd-table-retained-ports table)
  (append* (for/list ([(fd e) (in-hash table)])
             (fd-entry-ports e))))

