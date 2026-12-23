#lang racket

;;; magicsh/app/startup-config.rkt - startup boot scripts
;;;
;;; Two startup scripts are supported under ~/.config/magic/:
;;;
;;;   boot    shell source, executed first through the normal run-source
;;;           boundary (declarations, aliases, commands, cd, ...)
;;;   boot-r  repl source, evaluated second through the full
;;;           repl evaluator: define-sh/bind-shell-command, require,
;;;           Racket definitions, and environment snapshot APIs such as
;;;           (env-use (load-env PATH)) for automatic env loading.
;;;
;;; ~/.config/magic/config is reserved as the configuration file name; config
;;; loading/format support is intentionally left as a placeholder for now.
;;;
;;; Loading is best-effort: missing files are skipped, read errors and
;;; evaluator/parse failures are reported to the session error port and never
;;; abort TUI startup.  Both scripts only change the session (config-env,
;;; runtime-env, racket-context); process-wide Racket cwd/env are untouched.

(require "../exec/io.rkt"
         "../session.rkt"
         "startup-check.rkt")

(provide
 default-config-dir
 config-path
 boot-path boot-r-path
 shell-boot-path repl-boot-path
 shell-config-path repl-config-path
 (struct-out startup-file-result)
 (struct-out startup-result)
 startup-result-boot
 startup-result-boot-r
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

;; Path helpers (default-config-dir / config-path / boot-path / boot-r-path)
;; are provided by startup-check.rkt and re-exported above.

;; New naming aliases for the shell/repl boot script results.
(define startup-result-boot startup-result-shell)
(define startup-result-boot-r startup-result-repl)

(define (report-io-error sess path e)
  (io-write-err (session-io sess)
                (format "magicsh: startup script ~a: ~a\n"
                        path (exn-message e)))
  'read-error)

;; Returns (values source status) where status is 'missing, 'read-error, or #f.
(define (read-startup-source sess path)
  (cond
    [(not (file-exists? path))
     (values #f 'missing)]
    [else
     (with-handlers
         ([exn? (λ (e)
                  (values #f (report-io-error sess path e)))])
       (values (file->string path) #f))]))

(define (missing-status read-status)
  (and (not (eq? read-status 'missing)) read-status))

(define (load-shell-file sess path)
  (define-values (source read-status) (read-startup-source sess path))
  (cond
    [(not source)
     (values sess
             (startup-file-result 'shell path #f
                                  (missing-status read-status)))]
    [else
     (with-handlers
         ([exn? (λ (e)
                  (values sess
                          (startup-file-result
                           'shell path #t (report-io-error sess path e))))])
       (define-values (sess1 status _effects)
         (session-run-source sess source))
       (values sess1 (startup-file-result 'shell path #t status)))]))

(define (load-repl-file sess path)
  (define-values (source read-status) (read-startup-source sess path))
  (cond
    [(not source)
     (values sess
             (startup-file-result 'repl path #f
                                  (missing-status read-status)))]
    [else
     (with-handlers
         ([exn? (λ (e)
                  (values sess
                          (startup-file-result
                           'repl path #t (report-io-error sess path e))))])
       (define-values (sess1 status _vals _effects)
         (session-eval-repl sess source))
       (values sess1 (startup-file-result 'repl path #t status)))]))

;; Load the shell boot script first, then boot-r so the full repl script can
;; inspect/override shell settings and auto-load env snapshots.  The reserved
;; config file is not loaded yet (configuration feature placeholder).
;; Returns (values session' startup-result).
(define (load-startup-config sess
                             #:config-dir [config-dir (default-config-dir)]
                             #:boot-file [boot-file #f]
                             #:boot-r-file [boot-r-file #f]
                             #:shell-file [shell-file #f]
                             #:repl-file [repl-file #f])
  (define actual-boot (or boot-file shell-file (boot-path config-dir)))
  (define actual-boot-r (or boot-r-file repl-file (boot-r-path config-dir)))
  (define-values (sess1 shell-res)
    (load-shell-file sess actual-boot))
  (define-values (sess2 repl-res)
    (load-repl-file sess1 actual-boot-r))
  (values sess2 (startup-result shell-res repl-res)))
