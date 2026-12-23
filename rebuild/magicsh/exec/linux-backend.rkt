#lang racket

;;; rebuild/magicsh/exec/linux-backend.rkt
;;;
;;; Linux process/signal backend.  Bypasses Racket's subprocess/signal
;;; machinery completely: posix_spawnp with file actions and pgroups, signalfd
;;; driven foreground waiting, waitpid status decoding.

(require racket/list
         racket/port
         "../os/linux/fd.rkt"
         "../os/linux/process.rkt"
         "../os/linux/signal.rkt"
         "../env/process-env.rkt"
         "../env/fd.rkt"
         "io.rkt"
         "../os/process-ops.rkt"
         "foreground.rkt"
         "resolve.rkt"
         "../os/linux/child-manager.rkt")

(provide linux-process-ops linux-spawn-external linux-exec-replace!)

(define linux-process-ops
  (process-ops install-signal-policy!
               tty-fd?
               pipe-cloexec
               close-fd
               fd->port
               new-file-actions
               destroy-file-actions!
               file-actions-adddup2!
               file-actions-addopen!
               file-actions-addclose!
               file-actions-addchdir!
               (λ (path argv envp fa pgroup)
                 (child-manager-spawn! default-child-manager
                                       path argv envp fa pgroup
                                       #:kind 'shell))
               wait-pids-foreground!
               (λ () (wait-signal-events/timeout!
                      shell-watchdog-interval-ms))
               drain-signal-events!
               current-pgrp
               tcsetpgrp!
               send-signal!
               send-signal-pgrp!))

(define (pump-in child-in-port io)
  (thread
   (λ ()
     (with-handlers ([exn? void])
       (let loop ()
         (define b (io-read io))
         (unless (eof-object? b)
           (write-bytes b child-in-port)
           (loop))))
     (with-handlers ([exn? void]) (flush-output child-in-port))
     (with-handlers ([exn? void]) (close-output-port child-in-port)))))

(define (pump-out in-port write-fn)
  (thread
   (λ ()
     (with-handlers ([exn? void])
       (let loop ()
         (define b (read-bytes 65536 in-port))
         (unless (eof-object? b)
           (with-handlers ([exn? void]) (write-fn b))
           (loop))))
     (with-handlers ([exn? void]) (close-input-port in-port)))))

;; Spawn one external command using posix_spawnp + OS pipes, bridge its stdio
;; to the io capability through pump threads, and wait in the foreground with
;; shell signal handling.
(define (linux-spawn-external argv env cwd io)
  (cond
    [(null? argv)
     (io-write-err io "cannot spawn external command: empty argv\n")
     127]
    [else
     (define program (car argv))
     (define resolved (resolve-executable program env cwd))
     (cond
       [(not resolved)
        (io-write-err io (format "~a: command not found\n" program))
        127]
       [else
        (spawn-external-resolved resolved argv env cwd io)])]))

(define (spawn-external-resolved resolved argv env cwd io)
  (define program (or (and (pair? argv) (car argv)) resolved))
  (install-signal-policy!)
  ;; On a real terminal, let the child inherit stdin/stdout/stderr directly so
  ;; interactive full-screen programs can query/configure the tty.  The shell
  ;; lease has already switched the terminal to cooked mode and the foreground
  ;; wait hands the controlling tty to the child's process group.
  (define (run-terminal-inherited)
    (define fa (new-file-actions))
    (dynamic-wind
      void
      (λ ()
        (file-actions-addchdir! fa cwd)
        (define envp
          (append
           (for/list ([(name value) (in-hash env)])
             (string-append name "=" (if (string? value) value (format "~a" value))))
           (list #f)))
        (define pid
          (child-manager-spawn! default-child-manager
                                resolved (append argv (list #f)) envp fa 0
                                #:kind 'shell))
        (define-values (statuses _stopped)
          (wait-pids-foreground! (list pid) pid))
        (define status (hash-ref statuses pid 1))
        (if (exact-integer? status) status 1))
      (λ () (destroy-file-actions! fa))))
  (cond
    [(io-terminal? io)
     (with-handlers
         ([exn? (λ (e)
                  (io-write-err io (format "~a: ~a\n" program (exn-message e)))
                  126)])
       (run-terminal-inherited))]
    [else
     (spawn-external-piped resolved program argv env cwd io)]))

(define (spawn-external-piped resolved program argv env cwd io)
  (define in-r #f)
  (define in-w #f)
  (define out-r #f)
  (define out-w #f)
  (define err-r #f)
  (define err-w #f)
  (define fa #f)
  (define (cleanup-fds!)
    (for ([fd (in-list (list in-r in-w out-r out-w err-r err-w))])
      (when (and fd (>= fd 0)) (close-fd fd)))
    (when fa (destroy-file-actions! fa)))
  (with-handlers
      ([exn? (λ (e)
               (cleanup-fds!)
               (io-write-err io (format "~a: ~a\n" program (exn-message e)))
               126)])
    (define-values (in-r* in-w*) (pipe-cloexec))
    (define-values (out-r* out-w*) (pipe-cloexec))
    (define-values (err-r* err-w*) (pipe-cloexec))
    (set! in-r in-r*) (set! in-w in-w*)
    (set! out-r out-r*) (set! out-w out-w*)
    (set! err-r err-r*) (set! err-w err-w*)
    (set! fa (new-file-actions))
    (file-actions-addchdir! fa cwd)
    (file-actions-adddup2! fa in-r 0)
    (file-actions-adddup2! fa out-w 1)
    (file-actions-adddup2! fa err-w 2)
    (define envp
      (append
       (for/list ([(name value) (in-hash env)])
         (string-append name "=" (if (string? value) value (format "~a" value))))
       (list #f)))
    ;; pgroup 0 => child gets its own process group led by its pid.
    (define pid
      (child-manager-spawn! default-child-manager
                            resolved (append argv (list #f)) envp fa 0
                            #:kind 'shell))
    (destroy-file-actions! fa)
    (set! fa #f)
    ;; Parent keeps in-w / out-r / err-r.
    (close-fd in-r) (set! in-r #f)
    (close-fd out-w) (set! out-w #f)
    (close-fd err-w) (set! err-w #f)
    (define stdin-port (fd->port in-w '(write)))
    (define stdout-port (fd->port out-r '(read)))
    (define stderr-port (fd->port err-r '(read)))
    (define in-pump (pump-in stdin-port io))
    (define out-pump (pump-out stdout-port (λ (b) (io-write io b))))
    (define err-pump (pump-out stderr-port (λ (b) (io-write-err io b))))
    (define-values (statuses _stopped)
      (wait-pids-foreground! (list pid) pid))
    (when (thread-running? in-pump) (kill-thread in-pump))
    (when (thread? out-pump) (thread-wait out-pump))
    (when (thread? err-pump) (thread-wait err-pump))
    (define status (hash-ref statuses pid 1))
    (if (exact-integer? status) status 1)))

;; Replace the shell process image with an external command (POSIX exec).
;; Resolve the executable using the effective environment/cwd, switch the
;; host process cwd to runtime-env.cwd (magicsh keeps cwd out of the Racket
;; process otherwise), then execve.  The terminal lease has already restored
;; cooked mode before shell execution, so the replacement inherits a sane tty.
(define (apply-exec-fd-table! table)
  ;; Rewrite current process fds according to shell fd table entries before
  ;; execve.  Snapshot all source fds to non-conflicting CLOEXEC fds first so
  ;; dup2/close ordering cannot clobber a source.
  (unless (hash-empty? table)
    (define forbidden
      (list->set (append '(0 1 2) (hash-keys table))))
    (define min-temp
      (add1 (apply max 10 (hash-keys table))))
    (define temp-map (make-hash))   ; source-fd -> temp-fd
    (define temp-fds '())
    (define (snapshot! fd)
      (cond
        [(hash-ref temp-map fd #f)]
        [else
         (define t (dup-fd-from fd min-temp))
         (hash-set! temp-map fd t)
         (set! temp-fds (cons t temp-fds))
         t]))
    (dynamic-wind
      void
      (λ ()
        (define entries (sort (hash->list table) < #:key car))
        ;; Snapshot base targets and open-entry OS fds.
        (for ([p (in-list entries)])
          (define e (cdr p))
          (case (fd-entry-kind e)
            [(base)
             (unless (memv (fd-entry-target e) '(0 1 2))
               (error 'exec "invalid base fd target ~a" (fd-entry-target e)))
             (snapshot! (fd-entry-target e))]
            [(open)
             (define osfd (fd-entry-os-fd e))
             (unless osfd
               (error 'exec "cannot propagate non-OS fd entry for fd ~a" (car p)))
             (snapshot! osfd)]
            [else (void)]))
        (for ([p (in-list entries)])
          (define fd (car p))
          (define e (cdr p))
          (case (fd-entry-kind e)
            [(base)
             (dup2-fd! (hash-ref temp-map (fd-entry-target e)) fd)]
            [(open)
             (define osfd (fd-entry-os-fd e))
             (dup2-fd! (hash-ref temp-map osfd) fd)]
            [(closed)
             (close-fd fd)]
            [else (void)])))
      (λ ()
        (for ([t (in-list temp-fds)])
          (close-fd t))))))

(define (linux-exec-replace! argv env cwd [fd-table (hash)])
  (cond
    [(null? argv) (error 'exec "missing command")]
    [else
     (define program (car argv))
     (define resolved (resolve-executable program env cwd))
     (unless resolved
       (error 'exec "~a: command not found" program))
     (define envp
       (append
        (for/list ([(name value) (in-hash env)])
          (string-append name "=" (if (string? value) value (format "~a" value))))
        (list #f)))
     (define old-cwd (current-directory))
     (dynamic-wind
       void
       (λ ()
         (apply-exec-fd-table! fd-table)
         (current-directory cwd)
         (exec-process! resolved (append argv (list #f)) envp))
       (λ ()
         ;; Only reached when execve fails and the exception unwinds.
         (current-directory old-cwd)))]))
