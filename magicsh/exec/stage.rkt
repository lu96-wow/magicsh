#lang racket

;;; magicsh/exec/stage.rkt
;;;
;;; Shared stage-planning / execution semantics used by both the sequential
;;; fallback pipeline and the real process pipeline:
;;;   * one unified stage-plan value + canonical simple-command expansion
;;;   * shared pipeline exit-status rule (last / pipefail)
;;;   * in-memory byte readers for materialized stage output
;;;   * path resolution relative to runtime-env cwd (never process cwd)
;;;   * redirection-aware stage IO construction
;;;   * POSIX prefix-assignment / special-builtin stage dispatch

(require racket/list
         racket/port
         "../ast/model.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/fd.rkt"
         "../env/effective.rkt"
         "../env/warnings.rkt"
         "../posix/options.rkt"
         "../posix/alias-expand.rkt"
         "assign.rkt"
         "context.rkt"
         "io.rkt"
         "expand.rkt"
         "lookup.rkt"
         "resolve.rkt"
         "../syntax/word-expand.rkt")

(provide
 (struct-out stage-plan)
 plan-basic-stage
 resolve-process-stage
 pipeline-exit-status
 bytes-reader
 resolve-stage-path
 close-port-silently!
 call-with-stage-io
 expand-simple-command
 run-inproc-stage!
 run-inproc-stage-plan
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

;; ── shared stage plan ─────────────────────────────────────────────────

;; One plan shape shared by both pipeline backends.  `kind`:
;;   noop      : no words (redirs/assignments may still apply)
;;   command   : simple command dispatched through invoker/host
;;   direct    : lowered direct-command (handler procedure or program name)
;;   external  : resolved executable (process backend only)
;;   missing-command : unresolved direct-command program (process backend)
(struct stage-plan
  (kind
   argv             ; 'command: full argv; 'external: exec argv
   exe              ; 'external: resolved executable path
   handler          ; 'direct: procedure or #f
   handler-args
   program          ; 'direct: external program fallback / display name
   redirs
   assignments
   negated?
   special?
   display-name)
  #:transparent)

;; Backend-neutral planning: expand a stage command into the shared plan
;; shape.  Process-specific resolution (`resolve-process-stage`) is layered
;; on top; the sequential fallback consumes this plan directly.
(define (plan-basic-stage cmd ctx)
  (cond
    [(direct-command? cmd)
     (define-values (redirs ctx1)
       (expand-redirs/ctx-result (direct-command-redirs cmd) ctx))
     (values (stage-plan 'direct '() #f
                         (direct-command-handler cmd)
                         (direct-command-args cmd)
                         (direct-command-program cmd)
                         redirs '() #f #f (direct-command-name cmd))
             ctx1)]
    [(simple-command? cmd)
     (define-values (argv redirs assignments negated? ctx1 cmdsub-status)
       (expand-simple-command cmd ctx))
     (cond
       [(null? argv)
        ;; With no command name POSIX takes the status of the last command
        ;; substitution, or 0 when none ran.
        (define ctx2 (sh-ctx-with-status ctx1 (or cmdsub-status 0)))
        (values (stage-plan 'noop '() #f #f '() #f
                            redirs assignments negated? #f "")
                ctx2)]
       [else
        (define special?
          (command-special? (sh-ctx-config ctx1) (car argv)))
        (values (stage-plan 'command argv #f #f '() #f
                            redirs assignments negated? special? (car argv))
                ctx1)])]
    [else
     (error 'plan-basic-stage
            "stage command must be lowered first: ~s" cmd)]))

;; Process-backend planning: resolve direct-command/external programs into
;; concrete executable paths while preserving the shared plan semantics.
;; Unresolved commands stay in the `command` shape so the invoker reports 127
;; through the stage's redirections; a missing direct program also routes
;; through the invoker as a plain command argv.
(define (resolve-process-stage base ctx)
  (define kind (stage-plan-kind base))
  (define (as-external plan argv exe)
    (struct-copy stage-plan plan
                 [kind 'external]
                 [argv argv]
                 [exe exe]
                 [handler #f]
                 [handler-args '()]
                 [special? #f]))
  (cond
    [(eq? kind 'direct)
     (define handler (stage-plan-handler base))
     (cond
       [(procedure? handler) base]
       [else
        (define program (or (stage-plan-program base) ""))
        (define argv (cons program (stage-plan-handler-args base)))
        (define env (effective-process-env (sh-ctx-config ctx)
                                           (sh-ctx-runtime ctx)))
        (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
        (define exe (resolve-executable program env cwd))
        (if exe
            (as-external base argv exe)
            (struct-copy stage-plan base
                         [kind 'command]
                         [argv argv]
                         [handler #f]
                         [handler-args '()]
                         [program program]
                         [special? #f]
                         [display-name program]))])]
    [(eq? kind 'command)
     (define argv (stage-plan-argv base))
     (define cfg (sh-ctx-config ctx))
     (define name (car argv))
     (define-values (ckind detail) (classify-command cfg name))
     (cond
       [(eq? ckind 'external)
        (define stage-cfg
          (apply-temp-assignments cfg (stage-plan-assignments base) ctx))
        (define env (effective-process-env stage-cfg (sh-ctx-runtime ctx)))
        (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
        (define exe (resolve-executable detail env cwd))
        (if exe
            (as-external base (cons detail (cdr argv)) exe)
            base)]
       [else base])]
    [else base]))

;; Shared POSIX pipeline status rule: without pipefail the last stage status
;; wins; with pipefail the rightmost non-zero stage status wins.
(define (pipeline-exit-status pipefail? statuses)
  (cond
    [(null? statuses) 0]
    [pipefail?
     (let loop ([ss (reverse statuses)])
       (cond
         [(null? ss) 0]
         [(zero? (car ss)) (loop (cdr ss))]
         [else (car ss)]))]
    [else (car (reverse statuses))]))

;; ── shared stage planning / dispatch helpers ──────────────────────────

;; Expand a simple command's alias/words/redirections/assignments in the
;; canonical order.  Both the sequential and process pipeline backends use
;; this so expansion semantics cannot drift between them.
(define (expand-simple-command cmd ctx)
  (call-with-expansion-cmdsub-status
   (λ ()
     (define-values (words ctx0)
       (expand-command-aliases (simple-command-words cmd) ctx))
     (define-values (argv ctx1) (expand-words/ctx-result words ctx0))
     (define-values (redirs ctx2)
       (expand-redirs/ctx-result (simple-command-redirs cmd) ctx1))
     (define-values (assignments ctx3)
       (expand-assignments/ctx-result (simple-command-assignments cmd) ctx2))
     (values argv redirs assignments (simple-command-negated? cmd) ctx3))))

;; Run an in-process stage with POSIX assignment/special-builtin semantics.
;; INVOKE receives the prepared context and returns (values ctx' status).
;; Prefix assignments are temporary for ordinary commands, persistent for
;; special builtins, and exported for `exec`.
(define (run-inproc-stage! argv special? assignments base-ctx invoke)
  (define base-cfg (sh-ctx-config base-ctx))
  (define export-special?
    (and special? (pair? argv) (equal? (car argv) "exec")))
  (define stage-cfg
    (cond
      [export-special? (apply-temp-assignments base-cfg assignments base-ctx)]
      [special? (apply-standalone-assignments
                 base-cfg (sh-ctx-runtime base-ctx) assignments base-ctx)]
      [else (apply-temp-assignments base-cfg assignments base-ctx)]))
  (define c0 (sh-ctx-with-config base-ctx stage-cfg))
  (define-values (c1 status1) (invoke c0))
  (define cfg1
    (if special?
        (sh-ctx-config c1)
        (strip-temp-assignments base-cfg (sh-ctx-config c1) assignments)))
  (values (sh-ctx-with-config c1 cfg1) status1))

;; Apply prefix assignments for a command stage (exported temporarily).
(define (apply-temp-assignments cfg assignments [ctx #f])
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (define name (car a))
    (define value (cdr a))
    (define old (config-env-var-entry cfg name))
    (define cfg* (config-env-set-exported-var cfg name value))
    (when (and ctx
               (shell-option-enabled? (sh-ctx-runtime ctx) 'warn-overrides)
               old (not (config-tombstone? old)))
      (for ([line (in-list
                   (entry-override-warning-lines
                    'assignment 'vars name old
                    (config-env-var-entry cfg* name)))])
        (io-write-err (sh-ctx-io ctx) line)))
    cfg*))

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

(define (apply-standalone-assignments cfg rt assignments [ctx #f])
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (assign-var cfg rt (car a) (cdr a) ctx)))

;; Execute one non-external stage plan under an already-redirected stage IO.
;; Shared by the sequential fallback and the process pipeline so noop/direct/
;; command dispatch and negation status cannot drift between backends.
(define (run-inproc-stage-plan plan stage-base-ctx)
  (define kind (stage-plan-kind plan))
  (define assignments (stage-plan-assignments plan))
  (define base-cfg (sh-ctx-config stage-base-ctx))
  (define-values (ctx* status)
    (case kind
      [(noop)
       (define cfg* (apply-standalone-assignments
                     base-cfg (sh-ctx-runtime stage-base-ctx)
                     assignments stage-base-ctx))
       (values (sh-ctx-with-config stage-base-ctx cfg*)
               (sh-ctx-status stage-base-ctx))]
      [(direct)
       (define handler (stage-plan-handler plan))
       (cond
         [(procedure? handler)
          (handler (stage-plan-handler-args plan) stage-base-ctx)]
         [else
          (define program (or (stage-plan-program plan) ""))
          (define invoker (sh-ctx-invoker stage-base-ctx))
          (invoker stage-base-ctx
                   (cons program (stage-plan-handler-args plan)))])]
      [(command)
       (define argv (stage-plan-argv plan))
       (run-inproc-stage!
        argv (stage-plan-special? plan) assignments stage-base-ctx
        (λ (c) ((sh-ctx-invoker c) c argv)))]
      [else
       (error 'run-inproc-stage-plan
              "not an in-process stage kind: ~a" kind)]))
  (define effective-status
    (if (stage-plan-negated? plan)
        (if (zero? status) 1 0)
        status))
  (values (sh-ctx-with-status ctx* effective-status) effective-status))
