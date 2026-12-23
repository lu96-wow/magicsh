#lang racket

;;; rebuild/magicsh/exec/process-pipeline.rkt
;;;
;;; Full Linux process pipeline engine using the host process-ops backend:
;;; real OS pipes, posix_spawnp file actions, process groups, foreground
;;; waitpid/signalfd signal forwarding, background jobs and job table hooks.

(require racket/list
         racket/port
         racket/string
         "../ast/model.rkt"
         "../env/command-spec.rkt"
         "../posix/builtin-meta.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../env/fd.rkt"
         "../posix/options.rkt"
         (only-in "../os/linux/fd.rkt"
                  dup-fd-from call-with-process-umask
                  O_RDONLY O_RDWR O_WRONLY O_CREAT O_TRUNC O_APPEND O_CLOEXEC)
         "../jobs/table.rkt"
         "context.rkt"
         "expand.rkt"
         "io.rkt"
         "effect.rkt"
         "host.rkt"
         "../os/process-ops.rkt"
         "resolve.rkt"
         "lookup.rkt"
         "../posix/alias-expand.rkt"
         "../syntax/display.rkt"
         "../syntax/word-expand.rkt"
         "trace.rkt"
         "stage.rkt")

(provide run-process-pipeline!)

;; ── pipe/IO pump helpers ──────────────────────────────────────────────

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

;; ── external redirection file actions ──────────────────────────────────

(define (add-external-redirs! ops fa redirs pipe!
                             #:noclobber? [noclobber? #f]
                             #:umask [umask 0]
                             #:cwd [cwd #f])
  ;; Returns a list of (read-fd write-fd bytes) for here-doc input pipes;
  ;; the caller closes read-fd after spawn and starts writing bytes.
  (define addopen! (process-ops-fa-addopen! ops))
  (define addclose! (process-ops-fa-addclose! ops))
  (define adddup2! (process-ops-fa-adddup2! ops))
  (define file-mode (bitwise-and #o666 (bitwise-not umask)))
  (define heredoc-pending '())
  (for ([r (in-list redirs)])
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (unless (and (exact-nonnegative-integer? fd) (>= fd 0))
      (error 'magicsh "invalid fd ~a" fd))
    (case kind
      [(in)
       (addopen! fa fd val O_RDONLY 0)]
      [(inout)
       (addopen! fa fd val (bitwise-ior O_RDWR O_CREAT) file-mode)]
      [(out clobber append)
       (when (and noclobber? (eq? kind 'out))
         (define path
           (if (and cwd (not (absolute-path? val)))
               (path->string (build-path cwd val))
               val))
         (when (and (file-exists? path) (not (directory-exists? path)))
           (raise-expansion-error!
            (format "cannot overwrite existing file: ~a" val) 1)))
       (define flags
         (bitwise-ior O_WRONLY O_CREAT
                      (cond
                        [(eq? kind 'append) O_APPEND]
                        [(and (eq? kind 'out) noclobber?) 0]
                        [else O_TRUNC])))
       (addopen! fa fd val flags file-mode)]
      [(heredoc)
       (define-values (rd fd-w) (pipe!))
       (adddup2! fa rd fd)
       (set! heredoc-pending
             (cons (list rd fd-w (string->bytes/utf-8 val))
                   heredoc-pending))]
      [(dup)
       (cond
         [(and (exact-integer? val) (= val -1))
          (addclose! fa fd)]
         [(and (exact-nonnegative-integer? val) (>= val 0))
          (adddup2! fa val fd)]
         [else (error 'magicsh "unsupported fd dup target ~a" val)])]))
  (reverse heredoc-pending))

;; ── stage plans ───────────────────────────────────────────────────────

(struct pplan
  (kind             ; 'noop | 'inproc-command | 'inproc-direct | 'external
   argv             ; full argv for inproc-command; exec argv for external
   exe              ; resolved executable path for external
   handler          ; direct-command handler
   handler-args
   redirs
   assignments
   negated?
   special?
   display-name)
  #:transparent)

(define (expanded-stage-commands cmd ctx)
  (cond
    [(simple-command? cmd)
     (define-values (words ctx0)
       (expand-command-aliases (simple-command-words cmd) ctx))
     (define-values (argv ctx1) (expand-words/ctx-result words ctx0))
     (define-values (redirs ctx2)
       (expand-redirs/ctx-result (simple-command-redirs cmd) ctx1))
     (define-values (assignments ctx3)
       (expand-assignments/ctx-result (simple-command-assignments cmd) ctx2))
     (values argv redirs assignments (simple-command-negated? cmd) ctx3)]
    [else
     (error 'process-pipeline "stage command must be lowered first: ~s" cmd)]))

(define (plan-stage cmd ctx)
  (cond
    [(direct-command? cmd)
     (define-values (redirs ctx1)
       (expand-redirs/ctx-result (direct-command-redirs cmd) ctx))
     (define handler (direct-command-handler cmd))
     (define args (direct-command-args cmd))
     (define name (direct-command-name cmd))
     (cond
       [(procedure? handler)
        (values (pplan 'inproc-direct '() #f handler args redirs '() #f #f name) ctx1)]
       [else
        (define program (direct-command-program cmd))
        (define argv (cons program args))
        (define env (effective-process-env (sh-ctx-config ctx1) (sh-ctx-runtime ctx1)))
        (define cwd (runtime-env-cwd (sh-ctx-runtime ctx1)))
        (define exe (resolve-executable program env cwd))
        (values (if exe
                    (pplan 'external argv exe #f '() redirs '() #f #f name)
                    (pplan 'missing-command argv #f #f '() redirs '() #f #f program))
                ctx1)])]
    [(simple-command? cmd)
     (define-values (argv redirs assignments negated? ctx1)
       (expanded-stage-commands cmd ctx))
     (define plan
       (cond
         [(null? argv)
          (pplan 'noop '() #f #f '() redirs assignments negated? #f "")]
         [else
          (define cfg (sh-ctx-config ctx1))
          (define name (car argv))
          (define-values (kind program-name) (classify-command cfg name))
          (define special?
            (and (eq? kind 'in-process)
                 (command-spec? program-name)
                 (command-spec-special? program-name)))
          (case kind
            ;; Tombstone / missing definition are reported by the invoker through
            ;; the stage's redirected stderr (never fallback to external).
            [(missing-command missing-def)
             (pplan 'inproc-command argv #f #f '() redirs assignments negated? #f name)]
            [(in-process)
             (pplan 'inproc-command argv #f #f '() redirs assignments negated? special? name)]
            [(external)
             (define stage-cfg (apply-temp-assignments cfg assignments))
             (define env (effective-process-env stage-cfg (sh-ctx-runtime ctx1)))
             (define cwd (runtime-env-cwd (sh-ctx-runtime ctx1)))
             (define exe (resolve-executable program-name env cwd))
             (define exec-argv (cons program-name (cdr argv)))
             (if exe
                 (pplan 'external exec-argv exe #f '() redirs assignments negated? #f name)
                 ;; Unresolved program: route through invoker/host so the error
                 ;; respects stage redirections and returns status 127.
                 (pplan 'inproc-command argv #f #f '() redirs assignments negated? #f program-name))])]))
     (values plan ctx1)]
    [else
     (error 'process-pipeline "unsupported stage command: ~s" cmd)]))

;; ── main pipeline execution ────────────────────────────────────────────

(define (run-process-pipeline! pl ctx background?)
  (define ops (host-process-ops (sh-ctx-host ctx)))
  (unless (process-ops? ops)
    (error 'run-process-pipeline! "host has no process-ops backend"))
  ((process-ops-install-signals! ops))
  (define close-fd! (process-ops-close-fd! ops))
  (define pipe! (process-ops-pipe! ops))
  (define spawn! (process-ops-spawn-process! ops))
  (define new-fa! (process-ops-new-file-actions! ops))
  (define destroy-fa! (process-ops-destroy-file-actions! ops))
  (define fa-adddup2! (process-ops-fa-adddup2! ops))
  (define fa-addopen! (process-ops-fa-addopen! ops))
  (define fa-addchdir! (process-ops-fa-addchdir! ops))
  (define wait-foreground! (process-ops-wait-foreground! ops))
  (define top-io (sh-ctx-io ctx))
  ;; When the shell IO is a real terminal, top-level external stages should
  ;; inherit the terminal fds directly instead of being hidden behind pumps.
  ;; TUI/readline programs (top, less, vim, ...) require a tty on stdio.
  (define terminal-io? (io-terminal? top-io))

  (define cmds (pipeline-commands pl))
  (define stderr-pipes (pipeline-stderr-pipes pl))
  (define n (length cmds))
  (define (stage-pipe-stderr? i)
    (and (< i (sub1 n))
         (< i (length stderr-pipes))
         (list-ref stderr-pipes i)))
  (define isolated? (> n 1))
  (define plan-ctxs (make-vector n #f))
  (define-values (plans ctx-after-expansion)
    (if isolated?
        (values
         (for/list ([i (in-range n)])
           (define-values (plan c*) (plan-stage (list-ref cmds i) ctx))
           (vector-set! plan-ctxs i c*)
           plan)
         ctx)
        (for/fold ([acc '()] [c ctx]) ([cmd (in-list cmds)])
          (define-values (plan c*) (plan-stage cmd c))
          (values (append acc (list plan)) c*))))

    (define plan-vec (list->vector plans))
     (define external? (make-vector n #f))
     (for ([i (in-range n)])
       (vector-set! external? i (eq? (pplan-kind (vector-ref plan-vec i)) 'external)))
     (define conns (make-vector (if (= n 1) 0 (sub1 n)) #f))
     (define stage-pids (make-vector n #f))
     (define builtin-statuses (make-vector n #f))
     (define builtin-outputs (make-vector n #f))
     (define pump-threads '())      ; foreground output/err pump threads
     (define input-pumps '())       ; top stdin pump threads
     (define pgid #f)
     (define state-cur ctx-after-expansion)
     (define extra-effects '())

     ;; Create OS pipes for connections touching at least one external stage.
     (for ([i (in-range (sub1 n))])
       (when (or (vector-ref external? i)
                 (vector-ref external? (add1 i)))
         (define-values (r w) (pipe!))
         (vector-set! conns i (cons r w))))

     (for ([i (in-range n)])
       (define p (vector-ref plan-vec i))
       (define last? (= i (sub1 n)))
       (define kind (pplan-kind p))
       (define trace-ctx (if isolated? (vector-ref plan-ctxs i) state-cur))
       (define trace-items
         (case kind
           [(external inproc-command missing-command) (pplan-argv p)]
           [else '()]))
       (maybe-trace-command trace-ctx trace-items (pplan-assignments p))
       (if (eq? kind 'external)
           ;; ── external stage: spawn via posix_spawnp ──
           (let ()
             (define in-conn (and (> i 0) (vector-ref conns (sub1 i))))
             (define out-conn (and (not last?) (vector-ref conns i)))
             (define pipe-stderr? (stage-pipe-stderr? i))
             (define fa (new-fa!))
             ;; Bridge pipes for top-level stdin/stdout/stderr when no pipe
             ;; connection / explicit redirection exists.
             (define bridge-in-r #f) (define bridge-in-w #f)
             (define bridge-out-r #f) (define bridge-out-w #f)
             (define bridge-err-r #f) (define bridge-err-w #f)
             (define (maybe-bridge-in!)
               (cond
                 [in-conn (fa-adddup2! fa (car in-conn) 0)]
                 [background?
                  ;; Background job without input pipe gets /dev/null stdin.
                  (fa-addopen! fa 0 "/dev/null" O_RDONLY 0)]
                 [terminal-io?
                  ;; Foreground command owns the real tty (cooked by lease).
                  (void)]
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-in-r r) (set! bridge-in-w w)
                  (fa-adddup2! fa r 0)]))
             (define (maybe-bridge-out!)
               (cond
                 [out-conn (fa-adddup2! fa (cdr out-conn) 1)]
                 [terminal-io?
                  (void)]
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-out-r r) (set! bridge-out-w w)
                  (fa-adddup2! fa w 1)]))
             (define (maybe-bridge-err!)
               (cond
                 [(and out-conn pipe-stderr?)
                  (fa-adddup2! fa (cdr out-conn) 2)]
                 [terminal-io?
                  (void)]
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-err-r r) (set! bridge-err-w w)
                  (fa-adddup2! fa w 2)]))
             (define stage-ctx (if isolated? (vector-ref plan-ctxs i) state-cur))
             (define cwd (runtime-env-cwd (sh-ctx-runtime stage-ctx)))
             (define cfg-env
               (apply-temp-assignments (sh-ctx-config stage-ctx)
                                       (pplan-assignments p)))
             (define env (effective-process-env cfg-env (sh-ctx-runtime stage-ctx)))
             (define envp
               (append
                (for/list ([(name value) (in-hash env)])
                  (string-append name "=" (if (string? value) value (format "~a" value))))
                (list #f)))
             (fa-addchdir! fa cwd)
             (maybe-bridge-in!)
             (maybe-bridge-out!)
             (maybe-bridge-err!)
             (define shell-fds
               (merge-fd-tables
                (runtime-env-fd-table (sh-ctx-runtime stage-ctx))
                (io-fds (sh-ctx-io stage-ctx))))
             (define-values (fd-temp-map fd-temp-fds)
               (snapshot-fd-table-sources shell-fds))
             (add-fd-table-actions! ops fa shell-fds fd-temp-map)
             (define heredoc-pending
               (add-external-redirs!
                ops fa (pplan-redirs p) pipe!
                #:noclobber? (shell-option-enabled?
                              (sh-ctx-runtime stage-ctx) 'noclobber)
                #:umask (runtime-env-umask (sh-ctx-runtime stage-ctx))
                #:cwd cwd))
             (define use-pgid (or pgid 0))
             (define argv-with-null (append (pplan-argv p) (list #f)))
             (define pid
               (call-with-process-umask
                (runtime-env-umask (sh-ctx-runtime stage-ctx))
                (λ ()
                  (dynamic-wind
                    void
                    (λ ()
                      (spawn! (pplan-exe p) argv-with-null envp fa use-pgid))
                    (λ ()
                      (destroy-fa! fa)
                      (for ([t (in-list fd-temp-fds)]) (close-fd! t)))))))
             (for ([hp (in-list heredoc-pending)])
               (close-fd! (car hp))
               (write-fd-thread! ops (cadr hp) (caddr hp)))
             (unless pgid (set! pgid pid))
             (vector-set! stage-pids i pid)
             (set! extra-effects
                   (append extra-effects
                           (list (effect 'process/spawn (pplan-argv p)))))
             ;; Start top-level pumps (owned by threads).
             (cond
               [bridge-in-r
                (close-fd! bridge-in-r)
                (set! input-pumps
                      (cons (pump-io-to-fd top-io ops bridge-in-w) input-pumps))]
               [(and in-conn (> i 0) (not (vector-ref external? (sub1 i))))
                ;; Previous stage was in-process: write its captured bytes to
                ;; the pipe once the external child is running.
                (write-fd-thread! ops (cdr in-conn)
                                  (let ([pending (vector-ref builtin-outputs (sub1 i))])
                                    (if (bytes? pending) pending #"")))]
               [else (void)])
             (cond
               [bridge-out-r
                (close-fd! bridge-out-w)
                (set! pump-threads
                      (cons (pump-fd-to-io ops bridge-out-r
                                           (λ (b) (io-write top-io b)))
                            pump-threads))]
               [else (void)])
             (cond
               [bridge-err-r
                (close-fd! bridge-err-w)
                (set! pump-threads
                      (cons (pump-fd-to-io ops bridge-err-r
                                           (λ (b) (io-write-err top-io b)))
                            pump-threads))]
               [else (void)])
             ;; Parent closes pipe ends it no longer owns.
             (when in-conn
               (close-fd! (car in-conn))
               (when (vector-ref external? (sub1 i))
                 ;; previous external already closed write end; nothing else
                 (void)))
             (when out-conn
               (close-fd! (cdr out-conn))))
           ;; ── in-process stage (builtin / function / compound / noop) ──
           (let ()
             (define prev-ext? (and (> i 0) (vector-ref external? (sub1 i))))
             (define prev-conn (and prev-ext? (vector-ref conns (sub1 i))))
             (define prev-port
               (and prev-conn
                    ((process-ops-fd->port ops) (car prev-conn) '(read))))
             (define capture (and (not last?) (open-output-string)))
             (define base-read
               (cond
                 [prev-port (λ () (read-bytes 65536 prev-port))]
                 [(= i 0) (λ () (io-read top-io))]
                 [else (bytes-reader (or (vector-ref builtin-outputs (sub1 i)) #""))]))
             (define base-write
               (if last?
                   (λ (v) (io-write top-io v))
                   (λ (v) (io-write-value! capture v))))
             (define base-err
               (if (and (not last?) (stage-pipe-stderr? i))
                   base-write
                   (λ (v) (io-write-err top-io v))))
             (define assignments (pplan-assignments p))
             (define stage-input-ctx
               (if isolated? (vector-ref plan-ctxs i) state-cur))
             (define base-cfg (sh-ctx-config stage-input-ctx))
             (define-values (ctx* status)
               (call-with-stage-io
                stage-input-ctx (pplan-redirs p)
                base-read base-write base-err top-io
                #:read-buffer (if (zero? i)
                                  (io-read-buffer top-io)
                                  (io-new-read-buffer))
                (λ (stage-io)
                  (define stage-base-ctx (sh-ctx-with-io stage-input-ctx stage-io))
                  (case kind
                    [(noop)
                     (define cfg* (apply-standalone-assignments
                                   base-cfg (sh-ctx-runtime stage-base-ctx) assignments))
                     (values (sh-ctx-with-config stage-base-ctx cfg*) 0)]
                    [(inproc-direct)
                     ((pplan-handler p) (pplan-handler-args p) stage-base-ctx)]
                    [(inproc-command)
                     (define special? (pplan-special? p))
                     (define export-special?
                       (and special?
                            (equal? (car (pplan-argv p)) "exec")))
                     (define stage-cfg
                       (cond
                         [export-special? (apply-temp-assignments base-cfg assignments)]
                         [special? (apply-standalone-assignments
                                    base-cfg (sh-ctx-runtime stage-base-ctx) assignments)]
                         [else (apply-temp-assignments base-cfg assignments)]))
                     (define c0 (sh-ctx-with-config stage-base-ctx stage-cfg))
                     (define invoker (sh-ctx-invoker c0))
                     (define-values (c1 status1) (invoker c0 (pplan-argv p)))
                     (define cfg1
                       (if special?
                           (sh-ctx-config c1)
                           (strip-temp-assignments base-cfg (sh-ctx-config c1) assignments)))
                     (values (sh-ctx-with-config c1 cfg1) status1)]
                    [else (error 'process-pipeline "bad inproc kind: ~a" kind)]))))
             (when prev-port
               (close-port-silently! prev-port)
               ;; mark pipe consumed (fd closed by port close)
               (void))
             (define top-ctx (sh-ctx-with-io ctx* top-io))
             (define effective-status
               (if (pplan-negated? p)
                   (if (zero? status) 1 0)
                   status))
             (define ctx-final (sh-ctx-with-status top-ctx effective-status))
             (set! state-cur ctx-final)
             (vector-set! builtin-statuses i effective-status)
             (unless last?
               (define bytes (string->bytes/utf-8 (get-output-string capture)))
               (close-port-silently! capture)
               (vector-set! builtin-outputs i bytes)))))

     (define ext-pids
       (for/list ([i (in-range n)] #:when (vector-ref external? i))
         (vector-ref stage-pids i)))

     (cond
       [background?
        (cond
          [(null? ext-pids)
           ;; Builtin-only background already ran inline.
           (define status (vector-ref builtin-statuses (sub1 n)))
           (io-flush top-io)
           (values (sh-ctx-with-status state-cur status) status)]
          [else
           (define-values (jr rt*) (runtime-env-ensure-job-runtime
                                    (sh-ctx-runtime state-cur)))
           (define bg-pid
             (and (pair? ext-pids) (car (reverse ext-pids))))
           (define rt-with-bg
             (if bg-pid (runtime-env-with-last-bg-pid rt* bg-pid) rt*))
           (define state0
             (if (eq? rt-with-bg (sh-ctx-runtime state-cur))
                 state-cur
                 (sh-ctx-with-runtime state-cur rt-with-bg)))
           (define job
             (runtime-add-job! jr pgid ext-pids
                               (pipeline->display pl) 'running 0))
           (io-write top-io (format "[~a] ~a\n" (job-id job) pgid))
           (io-flush top-io)
           (define with-fx
             (struct-copy sh-ctx state0
                          [effects
                           (append (sh-ctx-effects state0)
                                   extra-effects
                                   (list (effect 'job/background (job-id job))))]))
           (values (sh-ctx-with-status with-fx 0) 0)])]
       [else
        (define-values (statuses stopped-pids)
          (if (pair? ext-pids)
              (wait-foreground! ext-pids pgid)
              (values (make-hasheqv) '())))
        ;; On normal completion, pump threads drain once children close pipes.
        ;; On stopped jobs pipes stay open; leave output pumps running.
        (for ([t (in-list input-pumps)])
          (when (thread-running? t) (kill-thread t)))
        (when (null? stopped-pids)
          (for ([t (in-list pump-threads)])
            (with-handlers ([exn? void]) (thread-wait t))))
        (define (stage-effective-status i)
          (if (vector-ref external? i)
              (let ([raw (hash-ref statuses (vector-ref stage-pids i) 1)])
                (if (pplan-negated? (vector-ref plan-vec i))
                    (if (zero? raw) 1 0)
                    raw))
              (vector-ref builtin-statuses i)))
        (define last-status (stage-effective-status (sub1 n)))
        (define base-status
          (cond
            [(and (shell-option-enabled? (sh-ctx-runtime state-cur) 'pipefail)
                  (null? stopped-pids))
             (let loop ([i (sub1 n)])
               (cond
                 [(< i 0) 0]
                 [else
                  (define st (stage-effective-status i))
                  (if (zero? st) (loop (sub1 i)) st)]))]
            [else last-status]))
        (io-flush top-io)
        (cond
          [(pair? stopped-pids)
           (define stop-status
             (if (< base-status 128)
                 (hash-ref statuses (car stopped-pids) (+ 128 20))
                 base-status))
           (define-values (jr rt*)
             (runtime-env-ensure-job-runtime (sh-ctx-runtime state-cur)))
           (define state0
             (if (eq? rt* (sh-ctx-runtime state-cur))
                 state-cur
                 (sh-ctx-with-runtime state-cur rt*)))
           (define job
             (runtime-add-job! jr pgid (reverse stopped-pids)
                               (pipeline->display pl) 'stopped stop-status))
           (io-write top-io
                     (format "[~a] Stopped    ~a\n"
                             (job-id job) (pipeline->display pl)))
           (io-flush top-io)
           (define with-fx
             (struct-copy sh-ctx state0
                          [effects
                           (append (sh-ctx-effects state0)
                                   extra-effects
                                   (list (effect 'job/stopped (job-id job))))]))
           (values (sh-ctx-with-status with-fx stop-status) stop-status)]
          [else
           (define base-ctx
             (if isolated?
                 (sh-ctx-restore-isolated ctx state-cur base-status)
                 state-cur))
           (define with-fx
             (if (null? extra-effects)
                 base-ctx
                 (struct-copy sh-ctx base-ctx
                              [effects (append (sh-ctx-effects base-ctx)
                                               extra-effects)])))
           (values (sh-ctx-with-status with-fx base-status) base-status)])]))
