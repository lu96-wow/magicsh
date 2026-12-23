#lang racket

;;; rebuild/magicsh/app/startup-config.rkt - startup configuration files
;;;
;;; Two startup configuration files are supported, under ~/.config/magic/:
;;;
;;;   config    shell source, executed first through the normal run-source
;;;             boundary (declarations, aliases, commands, cd, ...)
;;;   r-config  repl source, evaluated second through the full
;;;             repl evaluator: define-sh/bind-shell-command, require,
;;;             Racket definitions, and environment snapshot APIs such as
;;;             (env-use (load-env PATH)) for automatic env loading.
;;;
;;; Loading is best-effort: missing files are skipped, read errors and
;;; evaluator/parse failures are reported to the session error port and never
;;; abort TUI startup.  Both files only change the session (config-env,
;;; runtime-env, racket-context); process-wide Racket cwd/env are untouched.

(require "../exec/io.rkt"
         "../session.rkt")

(provide
 default-config-dir
 shell-config-path
 repl-config-path
 (struct-out startup-file-result)
 (struct-out startup-result)
 load-startup-config)

(struct startup-file-result
  (kind      ; 'shell | 'repl
   path
   loaded?   ; #t when the file existed and was read/executed
   status)   ; #f | integer runner status | 'read-error
  #:transparent)

(struct startup-result
  (shell
   repl)
  #:transparent)

;; ~/.config/magic (XDG-style layout, fixed under the user's home directory).
(define (default-config-dir)
  (build-path (find-system-path 'home-dir) ".config" "magic"))

(define (shell-config-path [config-dir (default-config-dir)])
  (build-path config-dir "config"))

(define (repl-config-path [config-dir (default-config-dir)])
  (build-path config-dir "r-config"))

(define (report-io-error sess path e)
  (io-write-err (session-io sess)
                (format "magicsh: startup config ~a: ~a\n"
                        path (exn-message e)))
  (values #f 'read-error))

;; Returns (values source-or-#f status); a missing file is silently skipped.
(define (read-startup-file sess kind path)
  (cond
    [(not (file-exists? path))
     (values #f (startup-file-result kind path #f #f))]
    [else
     (with-handlers
         ([exn? (λ (e)
                  (define-values (_src status) (report-io-error sess path e))
                  (values #f (startup-file-result kind path #f status)))])
       (values (file->string path)
               (startup-file-result kind path #t #f)))]))

(define (load-shell-file sess path)
  (define-values (source result)
    (read-startup-file sess 'shell path))
  (cond
    [(not source)
     (values sess result)]
    [else
     (define outcome
       (with-handlers
           ([exn? (λ (e)
                    (define-values (_src status) (report-io-error sess path e))
                    (cons #f status))])
         (define-values (sess1 status _effects)
           (session-run-source sess source))
         (cons sess1 status)))
     (values (car outcome)
             (startup-file-result 'shell path #t (cdr outcome)))]))

(define (load-repl-file sess path)
  (define-values (source result)
    (read-startup-file sess 'repl path))
  (cond
    [(not source)
     (values sess result)]
    [else
     (define outcome
       (with-handlers
           ([exn? (λ (e)
                    (define-values (_src status) (report-io-error sess path e))
                    (cons #f status))])
         (define-values (sess1 status _vals _effects)
           (session-eval-repl sess source))
         (cons sess1 status)))
     (values (car outcome)
             (startup-file-result 'repl path #t (cdr outcome)))]))

;; Load the shell config first, then the repl config so the full
;; repl file can inspect/override shell settings and auto-load env
;; snapshots.  Returns (values session' startup-result).
(define (load-startup-config sess
                             #:config-dir [config-dir (default-config-dir)]
                             #:shell-file [shell-file (shell-config-path config-dir)]
                             #:repl-file [repl-file
                                                 (repl-config-path config-dir)])
  (define-values (sess1 shell-res)
    (load-shell-file sess shell-file))
  (define-values (sess2 repl-res)
    (load-repl-file sess1 repl-file))
  (values sess2 (startup-result shell-res repl-res)))
