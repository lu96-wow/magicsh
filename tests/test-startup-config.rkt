#lang racket

;;; Tests for startup configuration loading:
;;;   ~/.config/magic/config    shell source
;;;   ~/.config/magic/r-config  repl source (full evaluator / env APIs)

(require rackunit
         racket/file
         racket/port
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/session.rkt"
         "../magicsh/app/startup-config.rkt")

(define (make-temp-dir)
  (define dir
    (build-path (find-system-path 'temp-dir)
                (format "magicsh-startup-~a-~a"
                        (current-milliseconds) (random 1000000))))
  (make-directory* dir)
  dir)

(define (write-file path text)
  (call-with-output-file path
    (λ (out) (display text out))
    #:exists 'truncate))

(define (capture-session)
  (define out (open-output-string))
  (define err (open-output-string))
  (define sess
    (make-session
     #:config-env default-config-env
     #:runtime-env (initial-runtime-env #:cwd "/work" #:env (hash))
     #:racket-context (make-racket-context)
     #:host (make-host (λ (_argv _env _cwd _io) 0))
     #:io (io-ports (open-input-string "") out err)))
  (values sess out err))

(test-case "startup config paths live under ~/.config/magic"
  (define dir (build-path "/home/someone" ".config" "magic"))
  (check-equal? (path->string (shell-config-path dir))
                "/home/someone/.config/magic/config")
  (check-equal? (path->string (repl-config-path dir))
                "/home/someone/.config/magic/r-config")
  (define default-dir (default-config-dir))
  (check-true (regexp-match? #rx"/\\.config/magic$"
                             (path->string default-dir))))

(test-case "missing startup config files are silently skipped"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (define-values (sess out err) (capture-session))
      (define-values (sess1 result)
        (load-startup-config sess #:config-dir dir))
      (check-equal? (session-config-env sess1) (session-config-env sess))
      (check-equal? (session-runtime-env sess1) (session-runtime-env sess))
      (check-false (startup-file-result-loaded?
                    (startup-result-shell result)))
      (check-false (startup-file-result-loaded?
                    (startup-result-repl result)))
      (check-equal? (get-output-string out) "")
      (check-equal? (get-output-string err) ""))
    (λ () (delete-directory/files dir))))

(test-case "shell config runs through run-source and only changes session state"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file (shell-config-path dir)
                  "export SHELL_CFG=yes\ncd /tmp\n")
      (define-values (sess _out err) (capture-session))
      (define-values (sess1 result)
        (load-startup-config sess #:config-dir dir))
      (define shell-res (startup-result-shell result))
      (check-true (startup-file-result-loaded? shell-res))
      (check-equal? (startup-file-result-status shell-res) 0)
      (check-equal? (config-env-var (session-config-env sess1) "SHELL_CFG")
                    "yes")
      (check-true (config-env-exported? (session-config-env sess1)
                                        "SHELL_CFG"))
      (check-equal? (runtime-env-cwd (session-runtime-env sess1)) "/tmp")
      (check-equal? (get-output-string err) ""))
    (λ () (delete-directory/files dir))))

(test-case "r-config has full repl + env API, including automatic load-env/env-use"
  (define dir (make-temp-dir))
  (define env-file (build-path dir "saved-env"))
  (dynamic-wind
    void
    (λ ()
      ;; First create an environment snapshot via the normal evaluator API.
      (define-values (seed-sess _out _err) (capture-session))
      (define-values (_s1 status _vals _fx)
        (session-eval-repl
         seed-sess
         (format
          "(save-env (env-set-exported-var (env-empty) \"AUTO\" \"loaded\") ~s)"
          (path->string env-file))))
      (check-equal? status 0)
      (check-true (file-exists? env-file))

      (write-file
       (repl-config-path dir)
       (string-append
        "(define offset 1)\n"
        "(define-sh (inc n) (sh-cmd \"echo\" (format \"~a\" (+ (string->number n) offset))))\n"
        "(bind-shell-command \"inc\" inc)\n"
        "(env-use (env-add (load-env " (format "~s" (path->string env-file)) ")\n"
        "                     (current-env)))\n"
        "(env-use (env-set-var (current-env) \"ORDER\" \"repl\"))\n"))
      (write-file (shell-config-path dir)
                  "export ORDER=shell\nexport FROM_SHELL=1\n")

      (define-values (sess out err) (capture-session))
      (define-values (sess1 result)
        (load-startup-config sess #:config-dir dir))
      (define shell-res (startup-result-shell result))
      (define rr-res (startup-result-repl result))
      (check-true (startup-file-result-loaded? shell-res))
      (check-true (startup-file-result-loaded? rr-res))
      (check-equal? (startup-file-result-status shell-res) 0)
      (check-equal? (startup-file-result-status rr-res) 0)
      (check-equal? (get-output-string err) "")

      (define cfg (session-config-env sess1))
      ;; env snapshot loaded and installed by r-config
      (check-equal? (config-env-var cfg "AUTO") "loaded")
      (check-true (config-env-exported? cfg "AUTO"))
      ;; shell config loaded first, r-config overrode ORDER
      (check-equal? (config-env-var cfg "FROM_SHELL") "1")
      (check-equal? (config-env-var cfg "ORDER") "repl")
      ;; define-sh + bind-shell-command from r-config
      (check-true (config-env-has-def? cfg 'inc))
      (check-true (config-env-has-binding? cfg "inc"))

      ;; The bound command executes with the Racket-side definition.
      (define run-out (open-output-string))
      (define-values (sess2 status2 _fx2)
        (session-run-source sess1 "inc 41"
                            #:io (io-ports (open-input-string "")
                                           run-out
                                           (open-output-string))))
      (check-equal? status2 0)
      (check-equal? (get-output-string run-out) "42\n")
      (check-true (session? sess2)))
    (λ () (delete-directory/files dir))))

(test-case "startup config errors are reported and do not block later files"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file (shell-config-path dir) "if then fi\n")
      (write-file (repl-config-path dir)
                  "(env-use (env-set-var (current-env) \"AFTER_ERR\" \"ok\"))\n"
                  )
      (define-values (sess out err) (capture-session))
      (define-values (sess1 result)
        (load-startup-config sess #:config-dir dir))
      (check-true (startup-file-result-loaded?
                   (startup-result-shell result)))
      (check-equal? (startup-file-result-status
                     (startup-result-shell result))
                    2)
      (check-true (startup-file-result-loaded?
                   (startup-result-repl result)))
      (check-equal? (startup-file-result-status
                     (startup-result-repl result))
                    0)
      (check-true (regexp-match? #rx"magicsh:"
                                 (get-output-string err)))
      (check-equal? (config-env-var (session-config-env sess1) "AFTER_ERR")
                    "ok")
      (check-equal? (get-output-string out) ""))

    (λ () (delete-directory/files dir))))
