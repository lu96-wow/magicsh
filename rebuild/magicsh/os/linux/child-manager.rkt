#lang racket

;;; rebuild/magicsh/os/linux/child-manager.rkt - unified child-process registry
;;;
;;; Every child spawned by the shell main process (shell jobs, helper service
;;; processes, one-shot captures) is registered here.  Signalfd remains the
;;; notification source for termination signals, but child reaping/status is
;;; centralized through explicit per-pid waitpid calls with a lock; we never
;;; use waitpid(-1)/wait4(0) and never depend on Racket subprocess machinery.
;;;
;;; Status consumption is single-owner: foreground waits, the job reaper, and
;;; helper supervisors each wait their own pids.  There is intentionally no
;;; generic poll-all API, because reaping a pid behind its owner's back would
;;; make the owner's later waitpid fail with ECHILD.  Wait loops poll with a
;;; short timeout so a lost SIGCHLD can delay a child status update but can
;;; never deadlock the shell or leave the terminal leased out forever.

(require racket/list
         "process.rkt"
         "signal.rkt")

(provide
 (struct-out child-record)
 make-child-manager
 default-child-manager
 child-manager-spawn!
 child-manager-register!
 child-manager-ref
 child-manager-wait-pid!
 child-manager-wait-exit!
 child-manager-send-signal!
 child-manager-send-signal-pgrp!
 child-manager-terminate!
 child-manager-unregister!
 child-manager-active-pids)

(struct child-record
  (pid
   kind          ; 'shell | 'helper | 'capture
   pgroup
   state         ; 'running | 'stopped | 'exited
   status        ; shell-style status (0, 1, 128+sig, ...)
   meta)         ; owner/job/helper metadata
  #:transparent)

(struct child-manager
  (lock
   table)        ; hash pid -> child-record
  #:transparent)

(define (make-child-manager)
  (child-manager (make-semaphore 1) (make-hash)))

(define default-child-manager (make-child-manager))

(define (with-manager-lock mgr thunk)
  (call-with-semaphore (child-manager-lock mgr) thunk))

;; Update one pid's state/status through waitpid(pid, flags) while holding the
;; manager lock.  Unregistered pids are still waited directly so legacy/fake
;; callers that synthesize job pids keep their old behaviour.
(define (wait-pid-update! mgr pid flags)
  (with-manager-lock
   mgr
   (λ ()
     (define rec (hash-ref (child-manager-table mgr) pid #f))
     (define-values (kind val) (wait-pid-status pid flags))
     (cond
       [(not rec) (values kind val)]
       [else
        (define old-state (child-record-state rec))
        (define old-status (child-record-status rec))
        (define state*
          (case kind
            [(exited signaled) 'exited]
            [(stopped) 'stopped]
            [(continued) 'running]
            [else old-state]))
        (define status*
          (case kind
            [(exited) val]
            [(signaled stopped) (+ 128 val)]
            [(continued) old-status]
            [else old-status]))
        ;; Exited/signaled children are fully reaped at this point; remove the
        ;; record so long-lived sessions do not accumulate one entry per
        ;; command.  The status is returned directly to this caller.
        (cond
          [(memq kind '(exited signaled))
           (hash-remove! (child-manager-table mgr) pid)]
          [(not (and (eq? state* old-state) (= status* old-status)))
           (hash-set! (child-manager-table mgr) pid
                      (struct-copy child-record rec
                                   [state state*]
                                   [status status*]))])
        (values kind val)]))))

(define (child-manager-register! mgr pid
                                 #:kind [kind 'shell]
                                 #:pgroup [pgroup #f]
                                 #:meta [meta #f])
  (with-manager-lock
   mgr
   (λ ()
     (hash-set! (child-manager-table mgr) pid
                (child-record pid kind pgroup 'running 0 meta))))
  pid)

(define (child-manager-spawn! mgr path argv envp fa pgroup
                              #:kind [kind 'shell]
                              #:meta [meta #f])
  (define pid (spawn-process! path argv envp fa pgroup))
  (child-manager-register! mgr pid #:kind kind #:pgroup pgroup #:meta meta))

(define (child-manager-ref mgr pid)
  (with-manager-lock mgr
    (λ () (hash-ref (child-manager-table mgr) pid #f))))

(define (child-manager-active-pids mgr)
  (with-manager-lock mgr
    (λ ()
      (for/list ([(pid rec) (in-hash (child-manager-table mgr))]
                 #:when (not (eq? (child-record-state rec) 'exited)))
        pid))))

;; Explicit per-pid wait.  Callers own the flags (WNOHANG/WUNTRACED).
(define (child-manager-wait-pid! mgr pid flags)
  (wait-pid-update! mgr pid flags))

;; Blocking-ish wait for a pid using short polling; no dependency on signalfd
;; delivery.  Returns a shell-style status, or 'timeout when #:timeout expires.
(define (child-manager-wait-exit! mgr pid
                                  #:timeout [timeout #f]
                                  #:poll-ms [poll-ms 5])
  (define start (current-inexact-milliseconds))
  (let loop ()
    (define-values (kind val)
      (wait-pid-update! mgr pid WNOHANG))
    (cond
      [(eq? kind 'exited) val]
      [(eq? kind 'signaled) (+ 128 val)]
      [(eq? kind 'error) 0] ; already reaped / unknown child
      [(and timeout
            (> (- (current-inexact-milliseconds) start) timeout))
       'timeout]
      [else
       (sleep (/ poll-ms 1000.0))
       (loop)])))

(define (child-manager-send-signal! mgr pid sig)
  (send-signal! pid sig))

(define (child-manager-send-signal-pgrp! mgr pgid sig)
  (send-signal-pgrp! pgid sig))

;; Terminate with SIGTERM, then SIGKILL after a short grace period, and reap.
(define (child-manager-terminate! mgr pid
                                  #:grace-ms [grace-ms 200]
                                  #:timeout-ms [timeout-ms 2000])
  (define rec (child-manager-ref mgr pid))
  (when (and rec (eq? (child-record-state rec) 'exited))
    (child-manager-unregister! mgr pid))
  (send-signal! pid SIGTERM)
  (define st (child-manager-wait-exit! mgr pid #:timeout grace-ms))
  (cond
    [(eq? st 'timeout)
     (send-signal! pid SIGKILL)
     (child-manager-wait-exit! mgr pid #:timeout timeout-ms)
     (child-manager-unregister! mgr pid)
     (void)]
    [else
     (child-manager-unregister! mgr pid)
     (void)]))

(define (child-manager-unregister! mgr pid)
  (with-manager-lock
   mgr
   (λ () (hash-remove! (child-manager-table mgr) pid)))
  (void))
