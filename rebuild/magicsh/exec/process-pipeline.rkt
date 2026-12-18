#lang racket

;;; rebuild/magicsh/exec/process-pipeline.rkt
;;;
;;; Full Linux process pipeline engine using the host process-ops backend:
;;; real OS pipes, posix_spawnp file actions, process groups, foreground
;;; waitpid/signalfd signal forwarding, background jobs and job table hooks.

(require racket/list
         racket/port
         racket/string
         "../syntax/ast.rkt"
         "../env/command-spec.rkt"
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../os/linux/fd.rkt"
         "../jobs/table.rkt"
         "context.rkt"
         "expand.rkt"
         "io.rkt"
         "effect.rkt"
         "host.rkt"
         "process-ops.rkt"
         "resolve.rkt"
         "display.rkt")

(provide run-process-pipeline!)

;; ── base helpers ──────────────────────────────────────────────────────

(define (close-port/noerr p)
  (when (port? p)
    (with-handlers ([exn? void])
      (cond
        [(input-port? p) (close-input-port p)]
        [(output-port? p) (close-output-port p)]))))

(define (bytes-reader bv)
  (define n (bytes-length bv))
  (define pos 0)
  (λ ()
    (if (>= pos n)
        eof
        (let ([end (min n (+ pos 65536))])
          (begin0 (subbytes bv pos end)
            (set! pos end))))))

(define (resolve-path ctx p)
  (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
  (if (absolute-path? p) p (path->complete-path p cwd)))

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

;; Stage IO with redirections applied left-to-right over base callbacks.
(define (call-with-stage-io ctx expanded-redirs
                            base-read base-write base-err top-io thunk)
  (define rfun base-read)
  (define wfun base-write)
  (define efun base-err)
  (define opened '())
  (define stdout-redirected? #f)
  (define (remember p) (set! opened (cons p opened)) p)
  (for ([r (in-list expanded-redirs)])
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (case kind
      [(in)
       (unless (= fd 0) (error 'magicsh "unsupported input fd ~a" fd))
       (define p (remember (open-input-file (resolve-path ctx val))))
       (set! rfun (λ () (read-bytes 65536 p)))]
      [(inout)
       (define-values (pin pout)
         (open-input-output-file (resolve-path ctx val) #:exists 'can-update))
       (remember pin) (remember pout)
       (cond
         [(= fd 0) (set! rfun (λ () (read-bytes 65536 pin)))]
         [(= fd 1) (set! wfun (λ (v) (io-write-value! pout v))) (set! stdout-redirected? #t)]
         [(= fd 2) (set! efun (λ (v) (io-write-value! pout v)))]
         [else (error 'magicsh "unsupported inout fd ~a" fd)])]
      [(out append)
       (define p
         (remember
          (open-output-file (resolve-path ctx val)
                            #:exists (if (eq? kind 'append) 'append 'truncate))))
       (define wf (λ (v) (io-write-value! p v)))
       (cond
         [(= fd 1) (set! wfun wf) (set! stdout-redirected? #t)]
         [(= fd 2) (set! efun wf)]
         [else (error 'magicsh "unsupported output fd ~a" fd)])]
      [(dup)
       (cond
         [(= val -1)
          (cond
            [(= fd 0) (set! rfun (λ () eof))]
            [(= fd 1) (set! wfun (λ (v) (void))) (set! stdout-redirected? #t)]
            [(= fd 2) (set! efun (λ (v) (void)))]
            [else (error 'magicsh "unsupported fd close ~a" fd)])]
         [(memv val '(0 1 2))
          (define target-fn
            (case val [(0) rfun] [(1) wfun] [(2) efun]))
          (cond
            [(= fd 0) (set! rfun target-fn)]
            [(= fd 1) (set! wfun target-fn) (set! stdout-redirected? #t)]
            [(= fd 2) (set! efun target-fn)]
            [else (error 'magicsh "unsupported redirection fd ~a" fd)])]
         [else (error 'magicsh "unsupported fd dup target ~a" val)])]))
  (define stage-io
    (io rfun wfun efun
        (λ () (io-flush top-io))
        (λ () (void))
        (and (io-terminal? top-io) (not stdout-redirected?))
        #f #f #f))
  (dynamic-wind
    void
    (λ () (thunk stage-io))
    (λ ()
      (for ([p (in-list opened)])
        (with-handlers ([exn? void])
          (when (output-port? p) (flush-output p))
          (close-port/noerr p)))
      (io-flush top-io))))

(define (apply-temp-assignments cfg assignments)
  (for/fold ([cfg cfg]) ([a (in-list assignments)])
    (config-env-set-exported-var cfg (car a) (cdr a))))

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

;; ── external redirection file actions ──────────────────────────────────

(define (add-external-redirs! ops fa redirs)
  (define addopen! (process-ops-fa-addopen! ops))
  (define addclose! (process-ops-fa-addclose! ops))
  (define adddup2! (process-ops-fa-adddup2! ops))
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
       (addopen! fa fd val (bitwise-ior O_RDWR O_CREAT) #o666)]
      [(out append)
       (define flags
         (bitwise-ior O_WRONLY O_CREAT
                      (if (eq? kind 'append) O_APPEND O_TRUNC)))
       (addopen! fa fd val flags #o666)]
      [(dup)
       (cond
         [(and (exact-integer? val) (= val -1))
          (addclose! fa fd)]
         [(and (exact-nonnegative-integer? val) (>= val 0))
          (adddup2! fa val fd)]
         [else (error 'magicsh "unsupported fd dup target ~a" val)])])))

;; ── command resolution for stage planning ──────────────────────────────

(define (resolve-alias-target cfg payload)
  (cond
    [(symbol? payload) (config-env-def cfg payload)]
    [(command-ref? payload) (config-env-resolve-ref cfg payload)]
    [(command-spec? payload) payload]
    [else #f]))

(define (classify-command cfg name)
  ;; -> (values kind program-name-or-#f)
  ;; kind = 'external | 'in-process | 'missing-command | 'missing-def
  (define entry (config-env-binding-entry cfg name))
  (cond
    [(config-tombstone? entry)
     (values 'missing-command name)]
    [(not entry)
     (values 'external name)]
    [else
     (define binding (config-env-binding cfg name))
     (define spec (and binding (config-env-resolve-ref cfg binding)))
     (cond
       [(not spec) (values 'missing-def name)]
       [else
        (let loop ([spec spec] [depth 0])
          (cond
            [(>= depth 20) (values 'in-process #f)]
            [(eq? (command-spec-kind spec) 'external)
             (values 'external (command-spec-payload spec))]
            [(eq? (command-spec-kind spec) 'alias)
             (define target (resolve-alias-target cfg (command-spec-payload spec)))
             (if target
                 (loop target (add1 depth))
                 (values 'missing-def name))]
            [else (values 'in-process #f)]))])]))

;; ── stage plans ───────────────────────────────────────────────────────

(struct pplan
  (kind             ; 'noop | 'inproc-command | 'inproc-direct | 'external
                    ;       | 'missing-command | 'missing-def
   argv             ; full argv for inproc-command; exec argv for external
   exe              ; resolved executable path for external
   handler          ; direct-command handler
   handler-args
   redirs
   assignments
   negated?
   display-name)
  #:transparent)

(define (expanded-stage-commands cmd ctx)
  (cond
    [(simple-command? cmd)
     (define words (simple-command-words cmd))
     (define argv (append-map (λ (wt) (expand-word-token/ctx wt ctx)) words))
     (define redirs (expand-redirs/ctx (simple-command-redirs cmd) ctx))
     (define assignments
       (for/list ([a (in-list (simple-command-assignments cmd))])
         (cons (car a) (expand-word-token->string/ctx (cdr a) ctx))))
     (values argv redirs assignments (simple-command-negated? cmd))]
    [else
     (error 'process-pipeline "stage command must be lowered first: ~s" cmd)]))

(define (plan-stage cmd ctx)
  (cond
    [(direct-command? cmd)
     (define redirs (expand-redirs/ctx (direct-command-redirs cmd) ctx))
     (define handler (direct-command-handler cmd))
     (define args (direct-command-args cmd))
     (define name (direct-command-name cmd))
     (cond
       [(procedure? handler)
        (pplan 'inproc-direct '() #f handler args redirs '() #f name)]
       [else
        (define program (direct-command-program cmd))
        (define argv (cons program args))
        (define env (effective-process-env (sh-ctx-config ctx) (sh-ctx-runtime ctx)))
        (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
        (define exe (resolve-executable program env cwd))
        (if exe
            (pplan 'external argv exe #f '() redirs '() #f name)
            (pplan 'missing-command argv #f #f '() redirs '() #f program))])]
    [(simple-command? cmd)
     (define-values (argv redirs assignments negated?)
       (expanded-stage-commands cmd ctx))
     (cond
       [(null? argv)
        (pplan 'noop '() #f #f '() redirs assignments negated? "")]
       [else
        (define cfg (sh-ctx-config ctx))
        (define name (car argv))
        (define-values (kind program-name) (classify-command cfg name))
        (case kind
          ;; Tombstone / missing definition are reported by the invoker through
          ;; the stage's redirected stderr (never fallback to external).
          [(missing-command missing-def)
           (pplan 'inproc-command argv #f #f '() redirs assignments negated? name)]
          [(in-process)
           (pplan 'inproc-command argv #f #f '() redirs assignments negated? name)]
          [(external)
           (define stage-cfg (apply-temp-assignments cfg assignments))
           (define env (effective-process-env stage-cfg (sh-ctx-runtime ctx)))
           (define cwd (runtime-env-cwd (sh-ctx-runtime ctx)))
           (define exe (resolve-executable program-name env cwd))
           (define exec-argv (cons program-name (cdr argv)))
           (if exe
               (pplan 'external exec-argv exe #f '() redirs assignments negated? name)
               ;; Unresolved program: route through invoker/host so the error
               ;; respects stage redirections and returns status 127.
               (pplan 'inproc-command argv #f #f '() redirs assignments negated? program-name))])])]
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

  (define cmds (pipeline-commands pl))
  (define stderr-pipes (pipeline-stderr-pipes pl))
  (define n (length cmds))
  (define (stage-pipe-stderr? i)
    (and (< i (sub1 n))
         (< i (length stderr-pipes))
         (list-ref stderr-pipes i)))
  (define plans (map (λ (cmd) (plan-stage cmd ctx)) cmds))

  ;; Missing command / missing-definition precheck before spawning anything.
  (define missing
    (for/first ([p (in-list plans)]
                #:when (memq (pplan-kind p) '(missing-command missing-def)))
      p))
  (cond
    [missing
     (case (pplan-kind missing)
       [(missing-command)
        (io-write-err top-io
                      (format "magicsh: ~a: command not found\n"
                              (pplan-display-name missing)))]
       [(missing-def)
        (io-write-err top-io
                      (format "magicsh: ~a: shell binding points to a missing definition\n"
                              (pplan-display-name missing)))])
     (define last-plan (list-ref plans (sub1 n)))
     (define effective
       (if (pplan-negated? last-plan) 0 127))
     (values (sh-ctx-with-status ctx effective) effective)]
    [else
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
     (define state-cur ctx)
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
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-in-r r) (set! bridge-in-w w)
                  (fa-adddup2! fa r 0)]))
             (define (maybe-bridge-out!)
               (cond
                 [out-conn (fa-adddup2! fa (cdr out-conn) 1)]
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-out-r r) (set! bridge-out-w w)
                  (fa-adddup2! fa w 1)]))
             (define (maybe-bridge-err!)
               (cond
                 [(and out-conn pipe-stderr?)
                  (fa-adddup2! fa (cdr out-conn) 2)]
                 [else
                  (define-values (r w) (pipe!))
                  (set! bridge-err-r r) (set! bridge-err-w w)
                  (fa-adddup2! fa w 2)]))
             (define cwd (runtime-env-cwd (sh-ctx-runtime state-cur)))
             (define cfg-env
               (apply-temp-assignments (sh-ctx-config state-cur)
                                       (pplan-assignments p)))
             (define env (effective-process-env cfg-env (sh-ctx-runtime state-cur)))
             (define envp
               (append
                (for/list ([(name value) (in-hash env)])
                  (string-append name "=" (if (string? value) value (format "~a" value))))
                (list #f)))
             (fa-addchdir! fa cwd)
             (maybe-bridge-in!)
             (maybe-bridge-out!)
             (maybe-bridge-err!)
             (add-external-redirs! ops fa (pplan-redirs p))
             (define use-pgid (or pgid 0))
             (define argv-with-null (append (pplan-argv p) (list #f)))
             (define pid (spawn! (pplan-exe p) argv-with-null envp fa use-pgid))
             (destroy-fa! fa)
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
             (define base-cfg (sh-ctx-config state-cur))
             (define-values (ctx* status)
               (call-with-stage-io
                state-cur (pplan-redirs p)
                base-read base-write base-err top-io
                (λ (stage-io)
                  (define stage-base-ctx (sh-ctx-with-io state-cur stage-io))
                  (case kind
                    [(noop)
                     (define cfg* (apply-standalone-assignments base-cfg assignments))
                     (values (sh-ctx-with-config stage-base-ctx cfg*) 0)]
                    [(inproc-direct)
                     ((pplan-handler p) (pplan-handler-args p) stage-base-ctx)]
                    [(inproc-command)
                     (define stage-cfg (apply-temp-assignments base-cfg assignments))
                     (define c0 (sh-ctx-with-config stage-base-ctx stage-cfg))
                     (define invoker (sh-ctx-invoker c0))
                     (define-values (c1 status1) (invoker c0 (pplan-argv p)))
                     (define cfg1
                       (strip-temp-assignments base-cfg (sh-ctx-config c1) assignments))
                     (values (sh-ctx-with-config c1 cfg1) status1)]
                    [else (error 'process-pipeline "bad inproc kind: ~a" kind)]))))
             (when prev-port
               (close-port/noerr prev-port)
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
               (close-port/noerr capture)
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
           (define state0
             (if (eq? rt* (sh-ctx-runtime state-cur))
                 state-cur
                 (sh-ctx-with-runtime state-cur rt*)))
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
        (define last-plan (vector-ref plan-vec (sub1 n)))
        (define last-external? (vector-ref external? (sub1 n)))
        (define raw-status
          (if last-external?
              (hash-ref statuses (vector-ref stage-pids (sub1 n)) 1)
              (vector-ref builtin-statuses (sub1 n))))
        (define base-status
          (if (and last-external? (pplan-negated? last-plan))
              (if (zero? raw-status) 1 0)
              raw-status))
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
           (define with-fx
             (if (null? extra-effects)
                 state-cur
                 (struct-copy sh-ctx state-cur
                              [effects (append (sh-ctx-effects state-cur)
                                               extra-effects)])))
           (values (sh-ctx-with-status with-fx base-status) base-status)])])]))
