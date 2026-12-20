#lang racket

;;; Tests for routing command execution errors into the notices/error window:
;;;   * io error capture tee's stderr and splits it into notice lines
;;;   * real shell/s-exp execution errors are captured from session stderr
;;;   * UI run-source / run-sexp capability notices open the notices window

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/effect.rkt"
         "../magicsh/session.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/context.rkt"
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

;; ── io error capture ──────────────────────────────────────────────────

(test-case "error-capturing io forwards stderr and splits notice lines"
  (define out (open-output-string))
  (define err (open-output-string))
  (define base (io-ports (open-input-string "") out err))
  (define-values (cap read-lines) (make-error-capturing-io base))
  (check-equal? (io-terminal? cap) (io-terminal? base))
  (check-equal? (get-output-string out) ""))

(test-case "error-capturing io records multiline bytes/string writes"
  (define out (open-output-string))
  (define err (open-output-string))
  (define base (io-ports (open-input-string "") out err))
  (define-values (cap read-lines) (make-error-capturing-io base))

  ;; Writes are still forwarded to the original error sink.
  (io-write-err cap "first line\nsecond ")
  (check-equal? (get-output-string err) "first line\nsecond ")
  (io-write-err cap #"line\r\n\n")
  (check-equal? (get-output-string err) "first line\nsecond line\r\n\n")
  (check-equal? (read-lines) '("first line" "second line"))
  ;; Draining resets the buffer.
  (check-equal? (read-lines) '())
  (io-write-err cap "again\n")
  (check-equal? (read-lines) '("again"))
  ;; Nothing leaked into stdout.
  (check-equal? (get-output-string out) ""))

(test-case "error-text->lines trims CR and drops blank lines"
  (check-equal? (error-text->lines "a\r\n\n  \nb\n") '("a" "b"))
  (check-equal? (error-text->lines "") '()))

;; ── real session execution errors ─────────────────────────────────────

(define (make-capture-session cfg)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define sess
    (make-session
     #:config-env cfg
     #:runtime-env (initial-runtime-env #:cwd "/work"
                                        #:env (hash "PATH" "/bin" "HOME" "/work"))
     #:racket-context (make-racket-context)
     #:host (make-host (λ (_argv _env _cwd _io) 0))
     #:io io))
  (values sess out err))

(test-case "shell command stderr is captured as notices and still forwarded"
  (define cfg (config-env-unbind-shell-command default-config-env "echo"))
  (define-values (sess _out err) (make-capture-session cfg))
  (define-values (cap read-lines) (make-error-capturing-io (session-io sess)))
  (define-values (sess* status _fx)
    (session-run-source sess "echo hi" #:io cap))
  (check-equal? status 127)
  (check-equal? (read-lines) '("magicsh: echo: command not found"))
  (check-true (regexp-match? #rx"command not found" (get-output-string err)))
  (check-equal? (session-config-env sess*) (session-config-env sess)))

(test-case "builtin failure stderr is captured as notices"
  (define-values (sess _out err) (make-capture-session default-config-env))
  (define-values (cap read-lines) (make-error-capturing-io (session-io sess)))
  (define-values (_sess* status _fx)
    (session-run-source sess "cd /no/such/directory" #:io cap))
  (check-equal? status 1)
  (define lines (read-lines))
  (check-equal? (length lines) 1)
  (check-true (string-contains? (car lines) "No such directory"))
  (check-true (regexp-match? #rx"No such directory" (get-output-string err))))

(test-case "s-exp read and runtime errors are captured as notices"
  (define-values (sess _out _err) (make-capture-session default-config-env))

  (define-values (cap1 read1) (make-error-capturing-io (session-io sess)))
  (define-values (_s1 st1 _vals1 _fx1)
    (session-eval-sexp sess "(" #:io cap1))
  (check-equal? st1 1)
  (define read-lines1 (read1))
  (check-true (pair? read-lines1))
  (check-true (string-contains? (car read-lines1) "read error"))

  (define-values (cap2 read2) (make-error-capturing-io (session-io sess)))
  (define-values (_s2 st2 _vals2 _fx2)
    (session-eval-sexp sess "(error \"boom\")" #:io cap2))
  (check-equal? st2 1)
  (define runtime-lines (read2))
  (check-true (pair? runtime-lines))
  (check-true (string-contains? (string-join runtime-lines "\n") "boom")))

;; ── UI capability notice routing ──────────────────────────────────────

(test-case "run-source capability notices open the notices window"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:rows 14 #:cols 60
     #:run-source
     (λ (sess _src)
       (values sess 1 #f (list "magicsh: foo: command not found"
                               "second detail line")))))
  (check-false (ui-notices-open? st0))
  (define-values (st1 ctx1 exit1)
    (ui-submit (type-text st0 ctx "foo") ctx))
  (check-false exit1)
  (check-equal? (ui-state-notices st1)
                '("magicsh: foo: command not found" "second detail line"))
  (check-true (ui-notices-open? st1))
  (check-equal? (ui-state-focus-id st1) 'input)
  (check-equal? (input-view-text (ui-state-input st1)) "")
  (define scr (ui-render st1 ctx1))
  (check-true (string-contains? (screen-text scr) "foo: command not found"))
  (check-true (string-contains? (screen-text scr) "second detail line")))

(test-case "run-sexp capability notices open the notices window"
  (define-values (st0 ctx _log)
    (make-test-ui
     default-display-profile
     #:rows 14 #:cols 60
     #:run-sexp
     (λ (sess _src)
       (values sess 1 '() #f (list "read error: boom")))))
  (check-false (ui-notices-open? st0))
  (define-values (st1 ctx1 _e1)
    (ui-handle-key st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st1)) 'sexp)
  (define-values (st2 ctx2 exit2)
    (ui-submit (type-text st1 ctx1 "x") ctx1))
  (check-false exit2)
  (check-equal? (ui-state-notices st2) '("read error: boom"))
  (check-true (ui-notices-open? st2))
  (check-true (string-contains? (screen-text (ui-render st2 ctx2))
                                "read error: boom")))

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
