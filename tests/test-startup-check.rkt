#lang racket

;;; Tests for startup preflight checks:
;;;   * OS / terminal precondition capture
;;;   * config directory and config script syntax checks
;;;   * fatal vs non-fatal classification and clear reporting

(require rackunit
         racket/file
         racket/port
         "../magicsh/app/startup-check.rkt")

(define (make-temp-dir)
  (define dir
    (build-path (find-system-path 'temp-dir)
                (format "magicsh-check-~a-~a"
                        (current-milliseconds) (random 1000000))))
  (make-directory* dir)
  dir)

(define (write-file path text)
  (call-with-output-file path
    (λ (out) (display text out))
    #:exists 'truncate))

(test-case "OS and terminal checks capture fatal preconditions"
  (define linux (check-os 'linux))
  (check-equal? (startup-check-status linux) 'ok)
  (check-false (startup-check-fatal? linux))
  (define other (check-os 'windows))
  (check-equal? (startup-check-status other) 'error)
  (check-true (startup-check-fatal? other))
  (check-true (string-contains? (startup-check-message other) "requires Linux"))

  (define tty (check-terminal #t))
  (check-equal? (startup-check-status tty) 'ok)
  (define not-tty (check-terminal #f))
  (check-equal? (startup-check-status not-tty) 'error)
  (check-true (startup-check-fatal? not-tty))
  (check-true (string-contains? (startup-check-message not-tty) "terminal")))

(test-case "missing config files are skipped without warnings"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (define checks
        (run-startup-checks #:os 'linux
                            #:terminal? #t
                            #:config-dir dir))
      (define by-id (for/hash ([c (in-list checks)]) (values (startup-check-id c) c)))
      (check-equal? (startup-check-status (hash-ref by-id 'os)) 'ok)
      (check-equal? (startup-check-status (hash-ref by-id 'terminal)) 'ok)
      (check-equal? (startup-check-status (hash-ref by-id 'config-dir)) 'ok)
      (check-equal? (startup-check-status (hash-ref by-id 'shell-config)) 'skipped)
      (check-equal? (startup-check-status (hash-ref by-id 'repl-config)) 'skipped)
      (check-false (startup-checks-fatal? checks))
      (define out (open-output-string))
      (check-false (report-startup-checks! checks out))
      (check-equal? (get-output-string out) ""))
    (λ () (delete-directory/files dir))))

(test-case "config script syntax checks report readable errors non-fatally"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file (shell-config-path dir) "export FOO=1\n")
      (write-file (repl-config-path dir) "(define x 1)\n")
      (define good-checks
        (run-startup-checks #:os 'linux
                            #:terminal? #t
                            #:config-dir dir))
      (define good-by-id
        (for/hash ([c (in-list good-checks)])
          (values (startup-check-id c) c)))
      (check-equal? (startup-check-status (hash-ref good-by-id 'shell-config)) 'ok)
      (check-equal? (startup-check-status (hash-ref good-by-id 'repl-config)) 'ok)
      (check-true (string-contains?
                   (startup-check-message (hash-ref good-by-id 'shell-config))
                   "syntax OK"))
      (check-true (string-contains?
                   (startup-check-message (hash-ref good-by-id 'repl-config))
                   "syntax OK"))

      ;; Broken shell and repl configs are captured per file, non-fatally.
      (write-file (shell-config-path dir) "if then fi\n")
      (write-file (repl-config-path dir) "(define x\n")
      (define bad-checks
        (run-startup-checks #:os 'linux
                            #:terminal? #t
                            #:config-dir dir))
      (define bad-by-id
        (for/hash ([c (in-list bad-checks)])
          (values (startup-check-id c) c)))
      (define sh-check (hash-ref bad-by-id 'shell-config))
      (define rp-check (hash-ref bad-by-id 'repl-config))
      (check-equal? (startup-check-status sh-check) 'error)
      (check-false (startup-check-fatal? sh-check))
      (check-true (string-contains? (startup-check-message sh-check)
                                    "shell syntax error"))
      (check-equal? (startup-check-status rp-check) 'error)
      (check-false (startup-check-fatal? rp-check))
      (check-true (string-contains? (startup-check-message rp-check)
                                    "repl syntax error"))
      (check-false (startup-checks-fatal? bad-checks))

      (define out (open-output-string))
      (check-false (report-startup-checks! bad-checks out))
      (define text (get-output-string out))
      (check-true (string-contains? text "[error] shell-config"))
      (check-true (string-contains? text "[error] repl-config")))
    (λ () (delete-directory/files dir))))

(test-case "config directory instead of file is captured; report returns fatal"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (define fake-shell (build-path dir "config"))
      (make-directory fake-shell)
      (define sh-check (check-shell-config-file fake-shell))
      (check-equal? (startup-check-status sh-check) 'error)
      (check-true (string-contains? (startup-check-message sh-check)
                                    "not a config file"))
      (define checks
        (list (check-os 'linux)
              (check-terminal #f)
              sh-check))
      (define out (open-output-string))
      (check-true (report-startup-checks! checks out))
      (define text (get-output-string out))
      (check-true (string-contains? text "[error] terminal"))
      (check-true (string-contains? text "[error] shell-config"))
      (define all-out (open-output-string))
      (check-true (report-startup-checks! checks all-out #:all? #t))
      (check-true (string-contains? (get-output-string all-out)
                                    "[ok] os")))
    (λ () (delete-directory/files dir))))
