#lang racket

;;; magicsh/app/startup-check.rkt - startup preconditions and config checks
;;;
;;; Lightweight preflight used by repl.rkt before the Linux terminal/TUI stack
;;; is loaded, plus a pure API used by tests and embedders.  Checks capture:
;;;   * operating system support (magicsh's OS/terminal backend is Linux)
;;;   * interactive terminal availability
;;;   * startup directory/file presence and readability
;;;   * shell boot script syntax (parse-shell) and repl boot-r read syntax
;;;
;;; Startup scripts live at ~/.config/magic/boot (shell) and boot-r (repl).
;;; ~/.config/magic/config is reserved as the configuration file name; its
;;; loading/format is intentionally a placeholder for now.
;;;
;;; Checks never execute startup code and never mutate session state.  OS and
;;; terminal failures are fatal; boot script problems are non-fatal and are
;;; reported clearly while the normal best-effort loader still runs later.

(require racket/file
         racket/list
         racket/string
         "../syntax/parser.rkt"
         "../ast/model.rkt")

(provide
 default-config-dir
 config-path
 boot-path boot-r-path
 shell-boot-path repl-boot-path
 ;; legacy aliases kept for existing embedders/tests
 shell-config-path repl-config-path
 (struct-out startup-check)
 startup-check-error?
 startup-check-fatal?
 startup-checks-fatal?
 check-os
 check-terminal
 check-config-dir
 check-boot-file
 check-boot-r-file
 check-shell-config-file
 check-repl-config-file
 run-startup-checks
 format-startup-check-line
 report-startup-checks!)

;; id      : symbol identifying the check (os, terminal, config-dir, ...)
;; status  : 'ok | 'skipped | 'error
;; fatal   : #t when an error must abort interactive startup
;; message : human-readable English diagnostic
(struct startup-check (id status fatal message) #:transparent)

(define (check-ok id message)
  (startup-check id 'ok #f message))

(define (check-skipped id message)
  (startup-check id 'skipped #f message))

(define (check-error id message [fatal? #f])
  (startup-check id 'error (and fatal? #t) message))

(define (startup-check-error? c)
  (eq? (startup-check-status c) 'error))

(define (startup-check-fatal? c)
  (and (startup-check-error? c)
       (startup-check-fatal c)
       #t))

(define (startup-checks-fatal? checks)
  (for/or ([c (in-list checks)]) (startup-check-fatal? c)))

;; ── config paths ──────────────────────────────────────────────────────

;; ~/.config/magic (XDG-style layout, fixed under the user's home directory).
(define (default-config-dir)
  (build-path (find-system-path 'home-dir) ".config" "magic"))

;; Startup scripts are boot (shell) and boot-r (repl).  config is reserved
;; as the configuration file name; its semantics/loader are a placeholder
;; until the configuration feature is implemented.
(define (boot-path [config-dir (default-config-dir)])
  (build-path config-dir "boot"))

(define (boot-r-path [config-dir (default-config-dir)])
  (build-path config-dir "boot-r"))

(define (config-path [config-dir (default-config-dir)])
  (build-path config-dir "config"))

(define shell-boot-path boot-path)
(define repl-boot-path boot-r-path)

;; Compatibility aliases: old names now resolve to the boot/boot-r scripts.
(define shell-config-path boot-path)
(define repl-config-path boot-r-path)

;; ── individual checks ─────────────────────────────────────────────────

(define (check-os [os (system-type 'os*)])
  (if (eq? os 'linux)
      (check-ok 'os "Linux supported")
      (check-error 'os
                   (format "magicsh requires Linux (detected: ~a)" os)
                   #t)))

(define (current-terminal?)
  (with-handlers ([exn? (λ (_) #f)])
    (define terminal? (dynamic-require 'tui 'terminal?))
    (and (procedure? terminal?) (terminal?))))

(define (check-terminal [is-terminal? (current-terminal?)])
  (if is-terminal?
      (check-ok 'terminal "interactive terminal detected")
      (check-error 'terminal
                   "stdin/stdout must be an interactive terminal (TTY)"
                   #t)))

(define (check-config-dir [config-dir (default-config-dir)])
  (cond
    [(directory-exists? config-dir)
     (check-ok 'config-dir (format "~a is a directory" config-dir))]
    [(file-exists? config-dir)
     (check-error 'config-dir
                  (format "~a exists but is not a directory" config-dir))]
    [else
     (check-skipped 'config-dir
                    (format "~a does not exist; no startup scripts loaded"
                            config-dir))]))

(define (parse-shell-config-source source)
  (with-handlers
      ([(λ (e) (shell-incomplete? e))
        (λ (e)
          (values #f
                  (format "incomplete shell syntax: ~a" (exn-message e))))]
       [exn:fail?
        (λ (e)
          (values #f (format "shell syntax error: ~a" (exn-message e))))])
    (define lines (parse-shell source))
    (values (length lines) #f)))

(define (parse-repl-config-source source)
  (with-handlers
      ([exn:fail?
        (λ (e)
          (values #f (format "repl syntax error: ~a" (exn-message e))))])
    (parameterize ([read-accept-reader #t])
      (define in (open-input-string source))
      (let loop ([count 0])
        (define v (read in))
        (if (eof-object? v)
            (values count #f)
            (loop (add1 count)))))))

(define (check-startup-config-file id kind path parse-source unit-name)
  (cond
    [(directory-exists? path)
     (check-error id (format "~a is a directory, not a startup script" path))]
    [(not (file-exists? path))
     (check-skipped id (format "~a not found (skipped)" path))]
    [else
     (with-handlers
         ([exn?
           (λ (e)
             (check-error id
                          (format "cannot read ~a: ~a"
                                  path (exn-message e))))])
       (define source (file->string path))
       (cond
         [(string=? (string-trim source) "")
          (check-ok id (format "~a is empty (~a)" path kind))]
         [else
          (define-values (count err)
            (parse-source source))
          (if err
              (check-error id (format "~a: ~a" path err))
              (check-ok id
                        (format "~a: ~a syntax OK (~a ~a)"
                                path kind count unit-name)))]))]))

(define (check-boot-file
         [path (boot-path)]
         [parse-source parse-shell-config-source])
  (check-startup-config-file 'boot "shell boot script" path
                             parse-source "lines"))

(define (check-boot-r-file
         [path (boot-r-path)]
         [parse-source parse-repl-config-source])
  (check-startup-config-file 'boot-r "repl boot-r script" path
                             parse-source "forms"))

;; Legacy aliases.
(define (check-shell-config-file
         [path (boot-path)]
         [parse-source parse-shell-config-source])
  (check-boot-file path parse-source))

(define (check-repl-config-file
         [path (boot-r-path)]
         [parse-source parse-repl-config-source])
  (check-boot-r-file path parse-source))

;; ── aggregate / reporting ─────────────────────────────────────────────

(define (run-startup-checks
         #:os [os (system-type 'os*)]
         #:terminal? [terminal? (current-terminal?)]
         #:config-dir [config-dir (default-config-dir)]
         #:boot-file [boot-file #f]
         #:boot-r-file [boot-r-file #f]
         #:shell-file [shell-file #f]
         #:repl-file [repl-file #f])
  (define actual-boot (or boot-file shell-file (boot-path config-dir)))
  (define actual-boot-r (or boot-r-file repl-file (boot-r-path config-dir)))
  (list (check-os os)
        (check-terminal terminal?)
        (check-config-dir config-dir)
        (check-boot-file actual-boot)
        (check-boot-r-file actual-boot-r)))

(define (status-label status)
  (case status
    [(ok) "ok"]
    [(skipped) "skipped"]
    [(error) "error"]
    [else (format "~a" status)]))

(define (format-startup-check-line c)
  (format "magicsh: startup check [~a] ~a: ~a"
          (status-label (startup-check-status c))
          (startup-check-id c)
          (startup-check-message c)))

;; Print warnings/errors by default; #:all? also prints ok/skipped lines.
;; Returns #t when a fatal check failed.
(define (report-startup-checks! checks
                                [port (current-error-port)]
                                #:all? [all? #f])
  (for ([c (in-list checks)]
        #:when (or all?
                   (not (memq (startup-check-status c) '(ok skipped)))))
    (displayln (format-startup-check-line c) port))
  (flush-output port)
  (startup-checks-fatal? checks))
