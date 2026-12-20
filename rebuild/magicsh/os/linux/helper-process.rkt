#lang racket

;;; rebuild/magicsh/os/linux/helper-process.rkt - managed helper OS process
;;;
;;; A helper process is a real child process (not a Racket place/thread) used
;;; for background services such as the docs helper.  It gets:
;;;   * its own process group (never foreground, never tcsetpgrp'd)
;;;   * stdin/stdout pipes carrying a plain-data sexpr protocol
;;;   * stderr redirected to /dev/null (errors are reported over protocol)
;;;   * registration in the unified child manager for wait/reap/shutdown
;;;
;;; Because it is a separate OS process, the helper may freely use Racket
;;; subprocess/threads/third-party libraries without touching the shell
;;; process's signalfd/SIGCHLD invalidity assumptions.

(require racket/list
         racket/port
         "../../env/process-env.rkt"
         "child-manager.rkt"
         "fd.rkt"
         "process.rkt")

(provide
 (struct-out helper-process)
 start-helper-process
 helper-send!
 helper-read!
 helper-pid
 helper-alive?
 helper-close-ports!
 helper-terminate!)

(struct helper-process
  (pid
   in-port       ; write end: requests to helper stdin
   out-port      ; read end: replies from helper stdout
   manager)
  #:transparent)

(define (resolve-command-path program)
  (define p
    (if (absolute-path? program)
        (if (path? program) program (string->path program))
        (or (find-executable-path program) program)))
  (if (path? p) (path->string p) (format "~a" p)))

(define (start-helper-process argv
                              #:env [env #f]
                              #:cwd [cwd (clean-path-string (current-directory))]
                              #:meta [meta #f]
                              #:manager [mgr default-child-manager])
  (define argv*
    (for/list ([a (in-list argv)])
      (cond
        [(path? a) (path->string a)]
        [(string? a) a]
        [else (error 'start-helper-process "argv entries must be strings/paths: ~s" a)])))
  (unless (pair? argv*)
    (error 'start-helper-process "argv must be a non-empty list"))
  (define env* (or env (process-environment-hash)))
  (define envp
    (append
     (for/list ([(k v) (in-hash env*)])
       (format "~a=~a" k v))
     (list #f)))
  (define program (resolve-command-path (car argv*)))
  (define-values (in-r in-w) (pipe-cloexec))
  (define-values (out-r out-w) (pipe-cloexec))
  (define fa (new-file-actions))
  (define pid #f)
  (with-handlers
      ([exn?
        (λ (e)
          (destroy-file-actions! fa)
          (for ([fd (in-list (list in-r in-w out-r out-w))])
            (close-fd fd))
          (raise e))])
    (file-actions-adddup2! fa in-r 0)
    (file-actions-adddup2! fa out-w 1)
    (file-actions-addopen! fa 2 "/dev/null" O_WRONLY 0)
    (file-actions-addchdir! fa cwd)
    (set! pid
          (child-manager-spawn! mgr
                                program
                                (append argv* (list #f))
                                envp
                                fa
                                0
                                #:kind 'helper
                                #:meta meta))
    (destroy-file-actions! fa))
  ;; Parent keeps in-w and out-r.
  (close-fd in-r)
  (close-fd out-w)
  (helper-process pid
                  (fd->port in-w '(write))
                  (fd->port out-r '(read))
                  mgr))

(define (helper-send! hp msg)
  (define p (helper-process-in-port hp))
  (write msg p)
  (newline p)
  (flush-output p)
  (void))

(define (helper-read! hp)
  (read (helper-process-out-port hp)))

(define (helper-pid hp) (helper-process-pid hp))

(define (helper-alive? hp)
  (define rec (child-manager-ref (helper-process-manager hp)
                                 (helper-process-pid hp)))
  (and rec (not (eq? (child-record-state rec) 'exited))))

(define (helper-close-ports! hp)
  (for ([p (in-list (list (helper-process-in-port hp)
                          (helper-process-out-port hp)))])
    (when p
      (with-handlers ([exn? void])
        (if (input-port? p)
            (close-input-port p)
            (close-output-port p)))))
  (void))

(define (helper-terminate! hp
                           #:grace-ms [grace-ms 200]
                           #:timeout-ms [timeout-ms 2000])
  (define mgr (helper-process-manager hp))
  (define pid (helper-process-pid hp))
  (helper-close-ports! hp)
  ;; Reap first if it already exited; otherwise SIGTERM, then SIGKILL.
  (define st (child-manager-wait-exit! mgr pid #:timeout 0))
  (cond
    [(eq? st 'timeout)
     (child-manager-terminate! mgr pid
                               #:grace-ms grace-ms
                               #:timeout-ms timeout-ms)]
    [else
     (child-manager-unregister! mgr pid)])
  (void))
