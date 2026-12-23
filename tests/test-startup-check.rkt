#lang racket

;;; Tests for startup preflight checks:
;;;   * OS / terminal precondition capture
;;;   * startup directory and boot/boot-r script syntax checks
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

(test-case "missing boot scripts are skipped without warnings"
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
      (check-equal? (startup-check-status (hash-ref by-id 'boot)) 'skipped)
      (check-equal? (startup-check-status (hash-ref by-id 'boot-r)) 'skipped)
      (check-false (startup-checks-fatal? checks))
      (define out (open-output-string))
      (check-false (report-startup-checks! checks out))
      (check-equal? (get-output-string out) ""))
    (λ () (delete-directory/files dir))))

(test-case "boot script syntax checks report readable errors non-fatally"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file (boot-path dir) "export FOO=1\n")
      (write-file (boot-r-path dir) "(define x 1)\n")
      (define good-checks
        (run-startup-checks #:os 'linux
                            #:terminal? #t
                            #:config-dir dir))
      (define good-by-id
        (for/hash ([c (in-list good-checks)])
          (values (startup-check-id c) c)))
      (check-equal? (startup-check-status (hash-ref good-by-id 'boot)) 'ok)
      (check-equal? (startup-check-status (hash-ref good-by-id 'boot-r)) 'ok)
      (check-true (string-contains?
                   (startup-check-message (hash-ref good-by-id 'boot))
                   "syntax OK"))
      (check-true (string-contains?
                   (startup-check-message (hash-ref good-by-id 'boot-r))
                   "syntax OK"))

      ;; Broken shell and repl configs are captured per file, non-fatally.
      (write-file (boot-path dir) "if then fi\n")
      (write-file (boot-r-path dir) "(define x\n")
      (define bad-checks
        (run-startup-checks #:os 'linux
                            #:terminal? #t
                            #:config-dir dir))
      (define bad-by-id
        (for/hash ([c (in-list bad-checks)])
          (values (startup-check-id c) c)))
      (define sh-check (hash-ref bad-by-id 'boot))
      (define rp-check (hash-ref bad-by-id 'boot-r))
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
      (check-true (string-contains? text "[error] boot"))
      (check-true (string-contains? text "[error] boot-r")))
    (λ () (delete-directory/files dir))))

(test-case "boot directory instead of file is captured; report returns fatal"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (define fake-shell (boot-path dir))
      (make-directory fake-shell)
      (define sh-check (check-boot-file fake-shell))
      (check-equal? (startup-check-status sh-check) 'error)
      (check-true (string-contains? (startup-check-message sh-check)
                                    "not a startup script"))
      (define checks
        (list (check-os 'linux)
              (check-terminal #f)
              sh-check))
      (define out (open-output-string))
      (check-true (report-startup-checks! checks out))
      (define text (get-output-string out))
      (check-true (string-contains? text "[error] terminal"))
      (check-true (string-contains? text "[error] boot"))
      (define all-out (open-output-string))
      (check-true (report-startup-checks! checks all-out #:all? #t))
      (check-true (string-contains? (get-output-string all-out)
                                    "[ok] os")))
    (λ () (delete-directory/files dir))))
