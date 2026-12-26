#lang racket

;;; magicsh/os/linux/process.rkt - Linux process, process-group, and waitpid FFI
;;;
;;; Why this exists instead of Racket's `subprocess`:
;;;   Racket CS reaps children with wait4(0, ...), which only waits for children
;;;   in the same process group.  A foreground job placed in its own process
;;;   group (needed for Ctrl+C / terminal handoff) is therefore not waited for
;;;   by subprocess-wait, which hangs.
;;;
;;; Responsibility:
;;;   * posix_spawnp with POSIX_SPAWN_SETPGROUP and file actions
;;;     (dup2/open/close/chdir) so redirections and working directory are
;;;     applied in the child without fork()
;;;   * reset child signal mask to empty and restore default dispositions
;;;   * pgrp/tcsetpgrp and signal-send syscalls
;;;   * waitpid status decoding
;;;
;;; Shell foreground-wait policy (tty handoff, forwarding INT/QUIT, raising
;;; shell-signaled) lives in exec/foreground.rkt.

(require ffi/unsafe
         "ffi.rkt"
         "fd.rkt"
         "signal.rkt")

(provide
 current-pid current-pgrp setpgid! pgrp-tty-fd? tcsetpgrp!
 send-signal! send-signal-pgrp!
 file-actions? new-file-actions destroy-file-actions!
 file-actions-adddup2! file-actions-addopen! file-actions-addclose!
 file-actions-addchdir!
 spawn-process!
 exec-process!
 wait-pid-status
 decode-raw-status decode-wait-status
 WNOHANG WUNTRACED WCONTINUED)

(define getpid-sys (libc-fn 'getpid (_fun -> _int)))
(define getpgrp (libc-fn 'getpgrp (_fun -> _int)))
(define setpgid (libc-fn 'setpgid (_fun _int _int -> _int)))
(define tcsetpgrp (libc-fn 'tcsetpgrp (_fun _int _int -> _int)))
(define waitpid (libc-fn 'waitpid (_fun _int _pointer _int -> _int)))
(define kill-sys (libc-fn 'kill (_fun _int _int -> _int)))

(define fa-init (libc-fn 'posix_spawn_file_actions_init (_fun _pointer -> _int)))
(define fa-destroy (libc-fn 'posix_spawn_file_actions_destroy (_fun _pointer -> _int)))
(define fa-adddup2 (libc-fn 'posix_spawn_file_actions_adddup2 (_fun _pointer _int _int -> _int)))
(define fa-addopen (libc-fn 'posix_spawn_file_actions_addopen
                            (_fun _pointer _int _string*/utf-8 _int _int -> _int)))
(define fa-addclose (libc-fn 'posix_spawn_file_actions_addclose (_fun _pointer _int -> _int)))
(define fa-addchdir (libc-fn 'posix_spawn_file_actions_addchdir_np
                             (_fun _pointer _string*/utf-8 -> _int)))

(define attr-init (libc-fn 'posix_spawnattr_init (_fun _pointer -> _int)))
(define attr-destroy (libc-fn 'posix_spawnattr_destroy (_fun _pointer -> _int)))
(define attr-setpgroup (libc-fn 'posix_spawnattr_setpgroup (_fun _pointer _int -> _int)))
(define attr-setflags (libc-fn 'posix_spawnattr_setflags (_fun _pointer _int16 -> _int)))
(define attr-setsigdefault (libc-fn 'posix_spawnattr_setsigdefault (_fun _pointer _pointer -> _int)))
(define attr-setsigmask (libc-fn 'posix_spawnattr_setsigmask (_fun _pointer _pointer -> _int)))
(define spawnp (libc-fn 'posix_spawnp
                        (_fun _pointer _string*/utf-8 _pointer _pointer
                              (_list i _string*/utf-8)
                              (_list i _string*/utf-8)
                              -> _int)))

(define execve-sys
  (libc-fn 'execve
           (_fun _string*/utf-8 (_list i _string*/utf-8) (_list i _string*/utf-8)
                 -> _int)))

(define POSIX_SPAWN_SETPGROUP 2)
(define POSIX_SPAWN_SETSIGDEF 4)
(define POSIX_SPAWN_SETSIGMASK 8)
(define WNOHANG 1)
(define WUNTRACED 2)
(define WCONTINUED 8)

(define (current-pid) (getpid-sys))
(define (current-pgrp) (getpgrp))
(define (setpgid! pid pgid) (zero? (setpgid pid pgid)))
(define (pgrp-tty-fd? fd) (tty-fd? fd))

(define (tcsetpgrp! fd pgid)
  (when (and (>= fd 0) (tty-fd? fd) pgid)
    (unless (zero? (tcsetpgrp fd pgid))
      (error 'tcsetpgrp! "tcsetpgrp failed"))))

(define (send-signal! pid sig)
  (zero? (kill-sys pid sig)))

(define (send-signal-pgrp! pgid sig)
  (zero? (kill-sys (- pgid) sig)))

;; ── file actions ──────────────────────────────────────────────────────

(struct file-actions (ptr [destroyed? #:mutable]))

(define (new-file-actions)
  (define ptr (malloc 256 'raw))
  (unless (zero? (fa-init ptr))
    (error 'new-file-actions "posix_spawn_file_actions_init failed"))
  (file-actions ptr #f))

(define (destroy-file-actions! fa)
  (when (file-actions? fa)
    (unless (file-actions-destroyed? fa)
      (fa-destroy (file-actions-ptr fa))
      (free (file-actions-ptr fa))
      (set-file-actions-destroyed?! fa #t)))
  (void))

(define (fa-check! r who)
  (unless (zero? r) (error who "posix_spawn file action failed: ~a" r)))

(define (file-actions-adddup2! fa oldfd newfd)
  (fa-check! (fa-adddup2 (file-actions-ptr fa) oldfd newfd)
             'file-actions-adddup2!)
  (void))

(define (file-actions-addopen! fa fd path flags mode)
  (fa-check! (fa-addopen (file-actions-ptr fa) fd path flags mode)
             'file-actions-addopen!)
  (void))

(define (file-actions-addclose! fa fd)
  (fa-check! (fa-addclose (file-actions-ptr fa) fd)
             'file-actions-addclose!)
  (void))

(define (file-actions-addchdir! fa path)
  (fa-check! (fa-addchdir (file-actions-ptr fa) path)
             'file-actions-addchdir!)
  (void))

;; ── spawn ─────────────────────────────────────────────────────────────

;; pgroup: #f / 0 (child becomes its own pgroup leader) / positive pgid
(define (spawn-process! path argv envp fa pgroup)
  (define attr (malloc 512 'raw))
  (define defs (malloc SIGNAL-MASK-SIZE 'raw))
  (define empty-mask (malloc SIGNAL-MASK-SIZE 'raw))
  (define child-ignored (current-child-ignored-signals))
  (unless (zero? (attr-init attr))
    (error 'spawn-process! "posix_spawnattr_init failed"))
  (dynamic-wind
    void
    (λ ()
      ;; Give children a clean signal environment:
      ;;   * empty signal mask: remove inherited SIGCHLD/SIGWINCH (and any
      ;;     shell-blocked signals) blocking before exec
      ;;   * default dispositions for interactive/termination signals: the
      ;;     shell ignores TSTP/TTIN/TTOU, Racket ignores PIPE, and the shell
      ;;     blocks INT/QUIT/HUP/TERM; caught dispositions reset on exec, but
      ;;     ignored ones persist and must be explicitly reset.
      ;;   * except signals the active shell context has as `trap '' SIG`:
      ;;     those are set to SIG_IGN around spawn and omitted from SIGDEF so
      ;;     the child inherits the ignored disposition (POSIX).
      (unless (zero? (sigemptyset defs))
        (error 'spawn-process! "sigemptyset failed"))
      (for ([sig (in-list (list SIGHUP SIGINT SIGQUIT SIGPIPE SIGTERM
                                SIGUSR1 SIGUSR2 SIGTSTP SIGTTIN SIGTTOU
                                SIGXCPU SIGXFSZ))]
            #:unless (memv sig child-ignored))
        (unless (zero? (sigaddset defs sig))
          (error 'spawn-process! "sigaddset failed")))
      (unless (zero? (attr-setsigdefault attr defs))
        (error 'spawn-process! "posix_spawnattr_setsigdefault failed"))
      (unless (zero? (sigemptyset empty-mask))
        (error 'spawn-process! "sigemptyset failed"))
      (unless (zero? (attr-setsigmask attr empty-mask))
        (error 'spawn-process! "posix_spawnattr_setsigmask failed"))
      (define flags
        (bitwise-ior POSIX_SPAWN_SETSIGDEF POSIX_SPAWN_SETSIGMASK
                     (if pgroup POSIX_SPAWN_SETPGROUP 0)))
      (unless (zero? (attr-setflags attr flags))
        (error 'spawn-process! "posix_spawnattr_setflags failed"))
      (when pgroup
        (unless (zero? (attr-setpgroup attr pgroup))
          (error 'spawn-process! "posix_spawnattr_setpgroup failed")))
      (define pidbuf (make-bytes 4 0))
      (define r
        (call-with-signal-ignores
         child-ignored
         (λ ()
           (spawnp pidbuf path
                   (file-actions-ptr fa)
                   attr
                   argv
                   envp))))
      (unless (zero? r)
        (error 'spawn-process! "posix_spawnp failed (~a): ~a" r path))
      (u32-le-ref pidbuf 0))
    (λ ()
      (attr-destroy attr)
      (free attr)
      (free defs)
      (free empty-mask))))

;; Replace the current process image.  Only returns on failure.
(define (exec-process! path argv envp)
  (define r (execve-sys path argv envp))
  (error 'exec-process! "execve failed (~a): ~a" r path))

;; ── wait / decode ─────────────────────────────────────────────────────

;; Returns (values kind value):
;;   'exited code | 'signaled sig | 'stopped sig | 'continued 0
;;   'running #f (WNOHANG, no state change) | 'error #f
(define (decode-raw-status raw)
  (cond
    [(= raw #xffff) (values 'continued 0)]
    [else
     (define low (bitwise-and raw #x7f))
     (cond
       [(zero? low)
        (values 'exited (bitwise-and (arithmetic-shift raw -8) #xff))]
       [(= low #x7f)
        (values 'stopped (bitwise-and (arithmetic-shift raw -8) #xff))]
       [else (values 'signaled low)])]))

(define (decode-wait-status raw)
  (define-values (kind val) (decode-raw-status raw))
  (case kind
    [(exited) val]
    [else (+ 128 val)]))

(define (wait-pid-status pid flags)
  (define sbuf (make-bytes 4 0))
  (define w (waitpid pid sbuf flags))
  (cond
    [(= w 0) (values 'running #f)]
    [(= w pid) (decode-raw-status (u32-le-ref sbuf 0))]
    [else (values 'error #f)]))
