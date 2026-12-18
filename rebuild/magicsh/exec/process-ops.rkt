#lang racket

;;; rebuild/magicsh/exec/process-ops.rkt
;;;
;;; Host process/signal capability bundle used by the shell pipeline and job
;;; control semantics.  Keeping these as explicit callbacks lets tests inject
;;; fake hosts with no OS process backend while the default host provides the
;;; Linux posix_spawn/waitpid/signalfd implementation.

(provide (struct-out process-ops))

(struct process-ops
  (install-signals!       ; () -> void
   tty-fd?                ; (fd int) -> boolean
   pipe!                  ; () -> (values rfd wfd)
   close-fd!              ; (fd int) -> void
   fd->port               ; (fd int, mode) -> port
   new-file-actions!      ; () -> file-actions
   destroy-file-actions!  ; (fa) -> void
   fa-adddup2!            ; (fa, oldfd, newfd) -> void
   fa-addopen!            ; (fa, fd, path, flags, mode) -> void
   fa-addclose!           ; (fa, fd) -> void
   fa-addchdir!           ; (fa, path) -> void
   spawn-process!         ; (path, argv-list, envp-list, fa, pgroup) -> pid
   wait-foreground!       ; (pids, pgid) -> (values statuses stopped-pids)
   wait-signal-events!    ; () -> listof signal-event
   drain-signal-events!   ; () -> listof signal-event
   current-pgrp           ; () -> int
   tcsetpgrp!             ; (fd, pgid) -> void
   send-signal!           ; (pid, sig) -> boolean
   send-signal-pgrp!)     ; (pgid, sig) -> boolean
  #:transparent)
