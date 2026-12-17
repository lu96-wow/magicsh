#lang racket

;;; magicsh - pipeline execution: builtin stages, pipes, external processes

(require racket/list
         racket/string
         racket/port
         "../syntax/ast.rkt"
         "../io.rkt"
         "../command.rkt"
         "../state.rkt"
         "../env.rkt"
         "../foreground.rkt"
         "../jobs/table.rkt"
         "../../os/linux/process.rkt"
         "../../os/linux/fd.rkt"
         "../../os/linux/signal.rkt"
         "expand.rkt"
         "resolve.rkt"
         "plan.rkt"
         "builtin-stage.rkt"
         "fd-bridge.rkt")

(provide run-pipeline!)

(define (run-pipeline! pipeline st top-io commands
                       [runtime (current-shell-runtime)]
                       [background? #f])
  (define cmds (pipeline-commands pipeline))
  (define n (length cmds))
  (define plans
    (for/list ([cmd (in-list cmds)])
      (cond
        [(direct-command? cmd)
         (define name (direct-command-name cmd))
         (define dargs (direct-command-args cmd))
         (define handler (direct-command-handler cmd))
         (define program (direct-command-program cmd))
         (define redirs (expand-redirs (direct-command-redirs cmd) st))
         (if (procedure? handler)
             (stage-plan #t handler dargs '() #f name redirs)
             (stage-plan #f #f '() (cons program dargs)
                         (resolve-executable program st) name redirs))]
        [else
         (define-values (args redirs) (expand-simple-command cmd st))
         (cond
           [(null? args)
            (stage-plan #t noop-command-handler '() '() #f "" redirs)]
           [else
            (define entry (command-table-ref commands (car args)))
            (cond
              [(command? entry)
               (stage-plan #t (command-handler entry) (cdr args)
                           '() #f (car args) redirs)]
              [(external-command? entry)
               (define program (external-command-program entry))
               (stage-plan #f #f '() (cons program (cdr args))
                           (resolve-executable program st) (car args) redirs)]
              [else
               (stage-plan #f #f '() args
                           (resolve-executable (car args) st)
                           (car args) redirs)])])])))
  ;; check missing commands before spawning anything
  (define missing? #f)
  (for ([p (in-list plans)])
    (unless (or (stage-plan-builtin? p) (stage-plan-exe p))
      (io-write-err top-io
                    (format "magicsh: ~a: command not found\n"
                            (stage-plan-display-name p)))
      (set! missing? #t)))
  (if missing?
      (values (shell-state-with-status st 127) 127)
      (let* ([plan-vec (list->vector plans)]
             [external? (make-vector n #f)]
             [_ (for ([i (in-range n)])
                  (vector-set! external? i
                               (not (stage-plan-builtin?
                                     (vector-ref plan-vec i)))))]
             [conns (make-vector (if (= n 1) 0 (sub1 n)) #f)]
             [stage-pids (make-vector n #f)]
             [builtin-statuses (make-vector n #f)]
             [builtin-outputs (make-vector n #f)]
             [threads '()]
             [pgid #f]
             [state-cur st])
        ;; Create OS pipes for connections touching at least one external stage.
        (for ([i (in-range (sub1 n))])
          (when (or (vector-ref external? i)
                    (vector-ref external? (add1 i)))
            (let-values ([(r w) (pipe-cloexec)])
              (vector-set! conns i (cons r w)))))
        (define (add-thread! t)
          (when (thread? t) (set! threads (cons t threads))))
        (for ([i (in-range n)])
          (define p (vector-ref plan-vec i))
          (define redirs (stage-plan-redirs p))
          (define builtin? (stage-plan-builtin? p))
          (define handler (stage-plan-handler p))
          (define handler-args (stage-plan-handler-args p))
          (define external-argv (stage-plan-external-argv p))
          (define exe (stage-plan-exe p))
          (define last? (= i (sub1 n)))
          (if builtin?
              (let ()
                (define prev-ext-port
                  (and (> i 0)
                       (vector-ref external? (sub1 i))
                       (fd->port
                        (car (vector-ref conns (sub1 i))) '(read))))
                (define base-read
                  (cond
                    [prev-ext-port (read-fd-port-reader prev-ext-port)]
                    [(= i 0) (λ () (io-read top-io))]
                    [(bytes? (vector-ref builtin-outputs (sub1 i)))
                     (bytes-reader (vector-ref builtin-outputs (sub1 i)))]
                    [else (λ () eof)]))
                (define base-write
                  (and last? (λ (v) (io-write top-io v))))
                (define base-err
                  (λ (v) (io-write-err top-io v)))
                (define-values (st* status out-redirected? captured)
                  (run-builtin-stage handler
                                     handler-args
                                     redirs state-cur top-io
                                     base-read base-write base-err
                                     prev-ext-port
                                     (not last?)))
                (set! state-cur st*)
                (vector-set! builtin-statuses i status)
                (unless last?
                  (if out-redirected?
                      (vector-set! builtin-outputs i 'redirected)
                      (vector-set! builtin-outputs i
                                   (or captured #"")))))
              (let* ([fa (new-file-actions)]
                     [in-conn (and (> i 0) (vector-ref conns (sub1 i)))]
                     [out-conn (and (not last?) (vector-ref conns i))]
                     [pid #f])
                (dynamic-wind
                  void
                  (λ ()
                    (file-actions-addchdir! fa (shell-state-cwd state-cur))
                    (when in-conn
                      (file-actions-adddup2! fa (car in-conn) 0))
                    (when out-conn
                      (file-actions-adddup2! fa (cdr out-conn) 1))
                    (add-external-redirs! fa redirs)
                    (define use-pgid (or pgid 0))
                    (set! pid (spawn-process!
                               exe
                               (append external-argv (list #f))
                               (environment-list (shell-state-env state-cur))
                               fa
                               use-pgid))
                    (unless pgid (set! pgid pid)))
                  (λ () (destroy-file-actions! fa)))
                (vector-set! stage-pids i pid)
                (when in-conn
                  (close-fd (car in-conn))
                  (when (not (vector-ref external? (sub1 i)))
                    (define wfd (cdr in-conn))
                    (define pending (vector-ref builtin-outputs (sub1 i)))
                    (if (eq? pending 'redirected)
                        (close-fd wfd)
                        (add-thread!
                         (write-fd-thread! wfd
                                           (if (bytes? pending) pending #""))))))
                (when out-conn
                  (close-fd (cdr out-conn))))))
        (define ext-pids
          (for/list ([i (in-range n)]
                     #:when (vector-ref external? i))
            (vector-ref stage-pids i)))
        (cond
          [background?
           (cond
             [(null? ext-pids)
              ;; builtin-only background: already ran inline; no process job
              (define status
                (if (vector-ref external? (sub1 n))
                    0
                    (vector-ref builtin-statuses (sub1 n))))
              (io-flush top-io)
              (values (shell-state-with-status state-cur status) status)]
             [else
              (define job
                (runtime-add-job! runtime pgid ext-pids
                                  (pipeline->display pipeline) 'running 0))
              (io-write top-io (format "[~a] ~a\n" (job-id job) pgid))
              (io-flush top-io)
              (values (shell-state-with-status state-cur 0) 0)])]
          [else
           (define-values (statuses stopped-pids)
             (if (pair? ext-pids)
                 (wait-pids-foreground! ext-pids pgid)
                 (values (make-hasheqv) '())))
           (for ([t (in-list threads)])
             (with-handlers ([exn? void]) (thread-wait t)))
           (define base-status
             (if (vector-ref external? (sub1 n))
                 (hash-ref statuses (vector-ref stage-pids (sub1 n)) 1)
                 (vector-ref builtin-statuses (sub1 n))))
           (cond
             [(pair? stopped-pids)
              (define stop-status
                (if (< base-status 128)
                    (hash-ref statuses (car stopped-pids) (+ 128 SIGTSTP))
                    base-status))
              (define job
                (runtime-add-job! runtime pgid (reverse stopped-pids)
                                  (pipeline->display pipeline)
                                  'stopped stop-status))
              (io-write top-io
                        (format "[~a] Stopped    ~a\n"
                                (job-id job) (pipeline->display pipeline)))
              (io-flush top-io)
              (values (shell-state-with-status state-cur stop-status)
                      stop-status)]
             [else
              (io-flush top-io)
              (values (shell-state-with-status state-cur base-status)
                      base-status)])]))))
