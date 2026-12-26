#lang racket

;;; magicsh/exec/worker-protocol.rkt
;;;
;;; Serializable protocol between the main shell and a background shell
;;; worker process.  Only pure shell data crosses the process boundary:
;;;   * shell AST (via ast/io sexpr IR)
;;;   * config-env snapshot (via env/snapshot codec)
;;;   * runtime shell-state subset (cwd/env/args/options/aliases/traps/umask)
;;;   * OS-backed shell fd table descriptors
;;; Racket namespaces, closures, ports, job-runtime and host capabilities are
;;; intentionally not serialized.

(require racket/list
         racket/string
         "../ast/io.rkt"
         "../env/config.rkt"
         "../env/snapshot.rkt"
         "../env/runtime.rkt"
         "../env/shell-state.rkt"
         "../env/fd.rkt"
         "../os/linux/fd.rkt"
         "io.rkt")

(provide
 worker-protocol-version
 worker-payload->sexpr
 worker-payload-from-sexpr
 runtime-env->worker-sexpr
 worker-sexpr->runtime-env
 fd-table->worker-specs
 worker-specs->fd-table)

(define worker-protocol-version 1)

;; ── payload envelope ─────────────────────────────────────────────────

(define (worker-payload->sexpr lines-sexpr config-sexpr runtime-sexpr)
  `(magicsh-worker-request
    (version ,worker-protocol-version)
    (lines ,lines-sexpr)
    (config ,config-sexpr)
    (runtime ,runtime-sexpr)))

(define (sexpr-field v key who)
  (unless (and (pair? v) (list? (cdr v)))
    (error who "expected association list, got: ~s" v))
  (define entry (assoc key (cdr v)))
  (unless entry (error who "missing field ~s in ~s" key v))
  (cadr entry))

(define (worker-payload-from-sexpr v)
  (unless (and (pair? v) (eq? (car v) 'magicsh-worker-request))
    (error 'worker-payload-from-sexpr
           "expected magicsh-worker-request, got: ~s" v))
  (define version (sexpr-field v 'version 'worker-payload-from-sexpr))
  (unless (= version worker-protocol-version)
    (error 'worker-payload-from-sexpr
           "unsupported worker protocol version: ~s" version))
  (values (sexpr-field v 'lines 'worker-payload-from-sexpr)
          (sexpr-field v 'config 'worker-payload-from-sexpr)
          (sexpr-field v 'runtime 'worker-payload-from-sexpr)))

;; ── hash/alist helpers ───────────────────────────────────────────────

(define (sorted-hash-entries h key->string)
  (sort (for/list ([(k v) (in-hash h)])
          (list k v))
        string<?
        #:key (λ (e) (key->string (car e)))))

(define (entries->hash entries who)
  (unless (list? entries)
    (error who "expected alist entries, got: ~s" entries))
  (for/hash ([e (in-list entries)])
    (unless (and (list? e) (= (length e) 2))
      (error who "malformed alist entry: ~s" e))
    (values (car e) (cadr e))))

;; ── fd table descriptors ─────────────────────────────────────────────

;; Convert a shell fd table to serializable specs.  Every "open" entry must
;; have an OS-backed port because only OS fds can be inherited by the worker.
(define (fd-table->worker-specs table)
  (define entries (sort (hash->list table) < #:key car))
  (for/list ([p (in-list entries)])
    (define fd (car p))
    (define e (cdr p))
    (case (fd-entry-kind e)
      [(closed) (list 'closed fd)]
      [(base) (list 'base fd (fd-entry-target e))]
      [(open)
       (define osfd (fd-entry-os-fd e))
       (unless osfd
         (error 'fd-table->worker-specs
                "fd ~a is not backed by an OS descriptor and cannot cross into a background worker"
                fd))
       (list 'open fd
             (if (fd-entry-in-port e) #t #f)
             (if (fd-entry-out-port e) #t #f))]
      [else (error 'fd-table->worker-specs "unknown fd entry: ~s" e)])))

(define (worker-specs->fd-table specs)
  (for/hash ([spec (in-list specs)])
    (unless (pair? spec)
      (error 'worker-specs->fd-table "bad fd spec: ~s" spec))
    (case (car spec)
      [(closed)
       (values (cadr spec) fd-closed-entry)]
      [(base)
       (values (cadr spec) (fd-base-entry (caddr spec)))]
      [(open)
       (define fd (cadr spec))
       (define in? (caddr spec))
       (define out? (cadddr spec))
       (define in-port #f)
       (define out-port #f)
       (cond
         [(and in? out?)
          (set! in-port (fd->port fd '(read)))
          (define out-fd (dup-fd-from fd (add1 fd)))
          (set! out-port (fd->port out-fd '(write)))]
         [in? (set! in-port (fd->port fd '(read)))]
         [out? (set! out-port (fd->port fd '(write)))]
         [else (error 'worker-specs->fd-table
                      "open fd ~a has no read/write direction" fd)])
       (define read-fn
         (and in-port (λ () (read-bytes 65536 in-port))))
       (define write-fn
         (and out-port (λ (v) (io-write-value! out-port v))))
       (values fd (fd-open-entry in-port out-port read-fn write-fn))]
      [else (error 'worker-specs->fd-table "unknown fd spec: ~s" spec)])))

;; ── runtime-env subset ───────────────────────────────────────────────

(define (runtime-env->worker-sexpr rt fd-specs)
  ;; fd-specs is accepted here so the runtime payload is self-contained and
  ;; decoding can rebuild the complete shell-state in one place.
  (define st (runtime-env-shell-state rt))
  (define cursor (shell-state-getopts st))
  (define env-entries
    (sorted-hash-entries (runtime-env-inherited-env rt)
                         (λ (k) (format "~a" k))))
  (define option-entries
    (sorted-hash-entries (shell-state-options st)
                         (λ (k) (format "~a" k))))
  (define alias-entries
    (sorted-hash-entries (shell-state-aliases st) values))
  (define trap-entries
    (sorted-hash-entries (shell-state-traps st) values))
  (define hash-entries
    (sorted-hash-entries (shell-state-hash-table st) values))
  `(worker-runtime
    (version ,worker-protocol-version)
    (cwd ,(runtime-env-cwd rt))
    (previous-cwd ,(runtime-env-previous-cwd rt))
    (env ,env-entries)
    (status ,(runtime-env-status rt))
    (args ,(runtime-env-args rt))
    (options ,option-entries)
    (aliases ,alias-entries)
    (traps ,trap-entries)
    (hash-table ,hash-entries)
    (getopts
     ,(if (getopts-cursor? cursor)
          `(some (optind ,(getopts-cursor-optind cursor))
                 (offset ,(getopts-cursor-offset cursor)))
          '(none)))
    (umask ,(shell-state-umask st))
    (shell-name ,(shell-state-shell-name st))
    (last-bg-pid ,(shell-state-last-bg-pid st))
    (interactive? ,(runtime-env-interactive? rt))
    (fd-specs ,fd-specs)))

(define (worker-sexpr->runtime-env v)
  (unless (and (pair? v) (eq? (car v) 'worker-runtime))
    (error 'worker-sexpr->runtime-env "expected worker-runtime, got: ~s" v))
  (define who 'worker-sexpr->runtime-env)
  (define version (sexpr-field v 'version who))
  (unless (= version worker-protocol-version)
    (error who "unsupported worker runtime version: ~s" version))
  (define fd-specs (sexpr-field v 'fd-specs who))
  (define fd-table (worker-specs->fd-table fd-specs))
  (define opts (entries->hash (sexpr-field v 'options who) who))
  (define aliases (entries->hash (sexpr-field v 'aliases who) who))
  (define traps (entries->hash (sexpr-field v 'traps who) who))
  (define hash-table (entries->hash (sexpr-field v 'hash-table who) who))
  (define getopts-node (sexpr-field v 'getopts who))
  (define getopts
    (cond
      [(equal? getopts-node '(none)) #f]
      [(and (pair? getopts-node) (eq? (car getopts-node) 'some))
       (define body (cadr getopts-node))
       (getopts-cursor (sexpr-field body 'optind who)
                       (sexpr-field body 'offset who))]
      [else (error who "bad getopts node: ~s" getopts-node)]))
  (define env (entries->hash (sexpr-field v 'env who) who))
  (define st
    (make-shell-state
     #:options opts
     #:aliases aliases
     #:traps traps
     #:hash-table hash-table
     #:getopts getopts
     #:umask (sexpr-field v 'umask who)
     #:shell-name (sexpr-field v 'shell-name who)
     #:last-bg-pid (sexpr-field v 'last-bg-pid who)
     #:fd-table fd-table))
  (define extra0
    (if (sexpr-field v 'interactive? who)
        (hash 'interactive? #t)
        (hash)))
  (runtime-env (sexpr-field v 'cwd who)
               env
               (sexpr-field v 'status who)
               (sexpr-field v 'args who)
               (sexpr-field v 'previous-cwd who)
               st
               extra0))
