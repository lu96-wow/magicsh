#lang racket

;;; magicsh/os/linux/signal.rkt - Linux signal policy and signalfd monitor
;;;
;;; Responsibility:
;;;   * own shell-relevant signal numbers and dispositions
;;;   * block the managed shell signals (HUP/INT/QUIT/TERM/USR1/USR2/CHLD) on
;;;     this OS thread and expose them through one nonblocking/cloexec signalfd
;;;   * ignore SIGTSTP/SIGTTIN/SIGTTOU so the shell cannot be stopped by its
;;;     own terminal; SIGWINCH remains owned by racket-tui; Racket remains
;;;     responsible for fatal fault signals and ignores SIGPIPE
;;;   * drain signalfd records into plain signal-event values
;;;   * carry the active child ignored-signal policy for posix_spawn (`trap ''`)
;;;
;;; This module deliberately does not use Racket signal handlers or raise
;;; exn:break?.  Shell-level interpretation is in os/signals.rkt.

(require racket/file
         racket/list
         racket/string
         ffi/unsafe
         ffi/unsafe/port
         "ffi.rkt")

(provide
 install-signal-ignores!
 install-signal-policy!
 signal-monitor-fd signal-monitor-evt
 drain-signal-events! wait-signal-events! wait-signal-events/timeout!
 (struct-out signal-event)
 sigemptyset sigaddset SIGNAL-MASK-SIZE
 SIGHUP SIGINT SIGQUIT SIGPIPE SIGKILL SIGTERM SIGCONT SIGSTOP SIGTSTP
 SIGTTIN SIGTTOU SIGCHLD SIGUSR1 SIGUSR2 SIGWINCH SIGXCPU SIGXFSZ
 required-shell-signal-mask shell-signal-mask-violations shell-signal-mask-ok?
 shell-watchdog-interval-ms
 worker-job-signal-mode
 current-child-ignored-signals
 call-with-signal-ignores)

(define SIGHUP 1)
(define SIGINT 2)
(define SIGQUIT 3)
(define SIGKILL 9)
(define SIGUSR1 10)
(define SIGUSR2 12)
(define SIGPIPE 13)
(define SIGTERM 15)
(define SIGCHLD 17)
(define SIGCONT 18)
(define SIGSTOP 19)
(define SIGTSTP 20)
(define SIGTTIN 21)
(define SIGTTOU 22)
(define SIGXCPU 24)
(define SIGXFSZ 25)
(define SIGWINCH 28)

(define SIG_IGN 1)
(define SIG_BLOCK 0)
(define SFD_NONBLOCK #x800)
(define SFD_CLOEXEC #x80000)
(define SIGNAL-MASK-SIZE 128)

(define signal-sys (libc-fn 'signal (_fun _int _intptr -> _intptr)))
(define sigemptyset (libc-fn 'sigemptyset (_fun _pointer -> _int)))
(define sigaddset (libc-fn 'sigaddset (_fun _pointer _int -> _int)))
(define sigprocmask (libc-fn 'sigprocmask (_fun _int _pointer _pointer -> _int)))
(define signalfd (libc-fn 'signalfd (_fun _int _pointer _int -> _int)))
(define read-fd-sys (libc-fn 'read (_fun _int _pointer _intptr -> _intptr)))

(define signal-ignores-installed? #f)

;; Worker jobs must remain stoppable by both job-control signals and terminal
;; SIGTSTP; unlike the main shell, they do not ignore TSTP/TTIN/TTOU.
(define worker-job-signal-mode (make-parameter #f))
(define (install-signal-ignores!)
  (unless signal-ignores-installed?
    (signal-sys SIGTSTP SIG_IGN)
    (signal-sys SIGTTIN SIG_IGN)
    (signal-sys SIGTTOU SIG_IGN)
    (set! signal-ignores-installed? #t))
  (void))

(struct signal-event (name number pid) #:transparent)
(struct signal-monitor (sfd mask wake-evt) #:transparent)

(define signal-monitor-state #f)

(define (make-signal-set sigs)
  (define buf (make-bytes SIGNAL-MASK-SIZE 0))
  (unless (zero? (sigemptyset buf))
    (error 'make-signal-set "sigemptyset failed"))
  (for ([sig (in-list sigs)])
    (unless (zero? (sigaddset buf sig))
      (error 'make-signal-set "sigaddset failed: ~a" sig)))
  buf)

(define (signal-number->name n)
  (case n
    [(1) 'hup]
    [(2) 'int]
    [(3) 'quit]
    [(10) 'usr1]
    [(12) 'usr2]
    [(15) 'term]
    [(17) 'chld]
    [else n]))

(define shell-signal-numbers
  (list SIGHUP SIGINT SIGQUIT SIGTERM SIGUSR1 SIGUSR2 SIGCHLD))

;; Dynamic policy used by posix_spawn: signal numbers that the active shell
;; context currently has as `trap '' SIG`.  spawn-process! temporarily sets
;; SIG_IGN for these in the parent and omits them from POSIX_SPAWN_SETSIGDEF
;; so the exec'ed child inherits the ignored disposition.
(define current-child-ignored-signals (make-parameter '()))

;; Temporarily set each signal in SIGS to SIG_IGN, restoring the previous
;; dispositions in a dynamic-wind.  Used only around posix_spawn so a child
;; can inherit ignored dispositions for `trap ''` traps.
(define (call-with-signal-ignores sigs thunk)
  (define unique (remove-duplicates sigs =))
  (cond
    [(null? unique) (thunk)]
    [else
     (define saved
       (for/list ([sig (in-list unique)])
         (cons sig (signal-sys sig SIG_IGN))))
     (dynamic-wind
       void
       thunk
       (λ ()
         (for ([p (in-list (reverse saved))])
           (signal-sys (car p) (cdr p)))))]))

;; Idempotent process-wide policy.  Must be installed before racket-tui's
;; resize monitor starts (it saves/restores the surrounding thread mask).
(define (install-signal-policy!)
  (unless (worker-job-signal-mode)
    (install-signal-ignores!))
  (unless signal-monitor-state
    (define mask (make-signal-set shell-signal-numbers))
    (define old (make-bytes SIGNAL-MASK-SIZE 0))
    (unless (zero? (sigprocmask SIG_BLOCK mask old))
      (error 'install-signal-policy! "sigprocmask(SIG_BLOCK) failed"))
    (define fd (signalfd -1 mask (bitwise-ior SFD_NONBLOCK SFD_CLOEXEC)))
    (when (negative? fd)
      (error 'install-signal-policy! "signalfd failed"))
    ;; unsafe-fd->evt caches per fd; keep the event object alive for sync.
    (define evt (handle-evt (unsafe-fd->evt fd 'read #f) (λ (_) 'signal)))
    (set! signal-monitor-state (signal-monitor fd mask evt)))
  signal-monitor-state)

(define (signal-monitor-fd)
  (signal-monitor-sfd (install-signal-policy!)))

(define (signal-monitor-evt)
  (signal-monitor-wake-evt (install-signal-policy!)))

(define (drain-signal-events!)
  (define m (install-signal-policy!))
  (let loop ([acc '()])
    (define buf (make-bytes 128 0))
    (define n (read-fd-sys (signal-monitor-sfd m) buf 128))
    (cond
      [(>= n 128)
       (define signo (u32-le-ref buf 0))
       (define pid (u32-le-ref buf 12))
       (loop (cons (signal-event (signal-number->name signo) signo pid) acc))]
      [else (reverse acc)])))

(define (wait-signal-events!)
  (let loop ()
    (define pending (drain-signal-events!))
    (if (pair? pending)
        pending
        (begin
          (sync (signal-monitor-evt))
          (loop)))))

;; Poll-wait variant: returns immediately when events are pending, otherwise
;; waits up to timeout-ms and returns '() (empty) if nothing arrived.  Callers
;; loop and rescan waitpid so lost SIGCHLD can never deadlock the shell.
(define (wait-signal-events/timeout! timeout-ms)
  (define pending (drain-signal-events!))
  (if (pair? pending)
      pending
      (begin
        (sync/timeout (/ (max 0 timeout-ms) 1000.0)
                      (signal-monitor-evt))
        (drain-signal-events!))))

;; ── runtime invariant guard ───────────────────────────────────────────

;; The shell's signalfd/job-control model assumes every OS thread in the shell
;; process blocks these termination/child signals.  Helper work that may use
;; Racket subprocess or foreign threads belongs in a separate helper process;
;; this guard catches accidental in-process thread creation early.
(define required-shell-signal-mask
  (for/fold ([m 0]) ([sig (in-list shell-signal-numbers)])
    (bitwise-ior m (arithmetic-shift 1 (sub1 sig)))))

(define (read-task-sigblk status-path)
  (with-handlers ([exn? (λ (_) #f)])
    (define line
      (for/first ([l (in-list (string-split (file->string status-path) "\n"))]
                  #:when (string-prefix? l "SigBlk:"))
        l))
    (and line
         (string->number (string-trim (substring line 7)) 16))))

(define (shell-signal-mask-violations)
  (with-handlers ([exn? (λ (_) '())])
    (for/list ([task (in-list (directory-list "/proc/self/task"))]
               #:do [(define status (build-path "/proc/self/task" task "status"))
                     (define mask (read-task-sigblk (path->string status)))]
               #:when (and mask
                           (not (= (bitwise-and mask required-shell-signal-mask)
                                   required-shell-signal-mask))))
      (path->string task))))

(define (shell-signal-mask-ok?)
  (null? (shell-signal-mask-violations)))

;; Event-driven paths wait on signalfd with no polling.  A 5-minute timeout /
;; watchdog is only a last-resort defense so a broken signal invariant cannot
;; hang the shell forever.
(define shell-watchdog-interval-ms (* 5 60 1000))
