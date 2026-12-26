#lang racket

;;; Tests for shell-vs-notices error routing:
;;;   * shell/repl stderr (command not found, builtin/syntax errors, repl
;;;     read/runtime errors) goes directly to the shell terminal io and never
;;;     into the notices window
;;;   * only uncaught internal/host exceptions become notices and open the
;;;     notices/error window
;;;   * UI run-source / run-repl capability notices still project to notices

(require rackunit
         racket/file
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/session.rkt"
         "../magicsh/app/lease-runtime.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/apps/notices.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

;; ── real session execution routing ────────────────────────────────────

(define (make-capture-session cfg
                              #:host [host (make-host (λ (_argv _env _cwd _io) 0))])
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define sess
    (make-session
     #:config-env cfg
     #:runtime-env (initial-runtime-env #:cwd "/work"
                                        #:env (hash "PATH" "/bin" "HOME" "/work"))
     #:racket-context (make-racket-context)
     #:host host
     #:io io))
  (values sess out err))

(test-case "shell stderr goes to the shell terminal io and not notices"
  (define cfg (config-env-unbind-shell-command default-config-env "echo"))
  (define-values (sess _out err) (make-capture-session cfg))
  (define-values (_sess status _exit-code notices)
    (run-command-with-runner (λ (t) (t)) #f sess "echo hi"))
  (check-equal? status 127)
  (check-equal? notices '())
  (check-true (regexp-match? #rx"command not found" (get-output-string err))))

(test-case "builtin failures and shell syntax errors stay on shell stderr"
  (define-values (sess _out err) (make-capture-session default-config-env))
  (define-values (_s1 st1 _e1 notices1)
    (run-command-with-runner (λ (t) (t)) #f sess "cd /no/such/directory"))
  (check-equal? st1 1)
  (check-equal? notices1 '())
  (check-true (string-contains? (get-output-string err) "No such directory"))

  (define-values (sess2 out2 err2) (make-capture-session default-config-env))
  (define-values (_s2 st2 _e2 notices2)
    (run-command-with-runner (λ (t) (t)) #f sess2 "if true; then echo x"))
  (check-equal? st2 2)
  (check-equal? notices2 '())
  (check-equal? (get-output-string out2) "")
  (check-true (string-contains? (get-output-string err2)
                                "unterminated if command")))

(test-case "sourced file syntax errors go to shell stderr"
  (define tmp (path->string (make-temporary-file "magicsh-route-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define bad-path (path->string (build-path tmp "bad.sh")))
      (with-output-to-file bad-path
        (λ () (display "if true; then echo x\n")))
      (define-values (sess out err)
        (make-capture-session default-config-env))
      (define-values (_s st _e notices)
        (run-command-with-runner (λ (t) (t)) #f sess
                                 (format "source ~a" bad-path)))
      (check-equal? st 2)
      (check-equal? notices '())
      (check-equal? (get-output-string out) "")
      (check-true (string-contains? (get-output-string err) "source: "))
      (check-true (string-contains? (get-output-string err)
                                    "unterminated if command")))
    (λ () (delete-directory/files tmp))))

(test-case "repl user errors go to shell stderr; internal exceptions become notices"
  (define-values (sess _out err) (make-capture-session default-config-env))
  (define-values (_s st _vals _e notices)
    (run-repl-with-runner (λ (t) (t)) #f sess "(error \"boom\")"))
  (check-equal? st 1)
  (check-equal? notices '())
  (check-true (string-contains? (get-output-string err) "boom"))

  ;; Uncaught host/project exception (spawn failure) is the only case routed
  ;; to the notices window.
  (define bad-host (make-host (λ (_argv _env _cwd _io)
                                (error "internal boom"))))
  (define-values (sess2 _out2 _err2)
    (make-capture-session default-config-env #:host bad-host))
  (define-values (_s2 st2 _e2 notices2)
    (run-command-with-runner (λ (t) (t)) #f sess2 "no_such_external_program"))
  (check-equal? st2 1)
  (check-equal? (length notices2) 1)
  (check-true (string-contains? (car notices2) "internal boom")))

;; ── UI capability notice routing ──────────────────────────────────────

(test-case "run-source capability notices open the notices window"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:rows 14 #:cols 60
     #:run-source
     (λ (sess _src)
       (values sess 1 #f (list "magicsh: internal error: foo"
                               "second detail line")))))
  (check-false (ui-notices-open? st0))
  (define-values (st1 ctx1 exit1)
    (ui-submit (type-text st0 ctx "foo") ctx))
  (check-false exit1)
  (check-equal? (ui-state-notices st1)
                '("magicsh: internal error: foo" "second detail line"))
  (check-true (ui-notices-open? st1))
  (check-equal? (ui-state-focus-id st1) 'input)
  (check-equal? (input-view-text (ui-state-input st1)) "")
  (define scr (ui-render st1 ctx1))
  (check-true (string-contains? (screen-text scr) "internal error: foo"))
  (check-true (string-contains? (screen-text scr) "second detail line")))

(test-case "run-repl capability notices open the notices window"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:rows 14 #:cols 60
     #:run-repl
     (λ (sess _src)
       (values sess 1 '() #f (list "magicsh: internal failure: boom")))))
  (check-false (ui-notices-open? st0))
  (define-values (st1 ctx1 _e1)
    (ui-handle-key st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (define-values (st2 ctx2 exit2)
    (ui-submit (type-text st1 ctx1 "x") ctx1))
  (check-false exit2)
  (check-equal? (ui-state-notices st2) '("magicsh: internal failure: boom"))
  (check-true (ui-notices-open? st2))
  (check-true (string-contains? (screen-text (ui-render st2 ctx2))
                                "internal failure: boom")))

(test-case "capability notices may be returned as a single string"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:rows 12 #:cols 60
     #:run-source (λ (sess _src) (values sess 1 #f "one line error"))))
  (define-values (st1 _ctx1 _e1)
    (ui-submit (type-text st0 ctx "x") ctx))
  (check-equal? (ui-state-notices st1) '("one line error"))
  (check-true (ui-notices-open? st1)))
