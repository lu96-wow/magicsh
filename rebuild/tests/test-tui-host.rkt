#lang racket

;;; Headless tests for TUI host pieces and end-to-end headless UI controller
;;; flows using real session execution without a terminal.

(require rackunit
         racket/list
         racket/port
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/env/diff.rkt"
         "../magicsh/env/snapshot.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/effect.rkt"
         "../magicsh/session.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/apps/notices.rkt"
         "../magicsh/jobs/table.rkt"
         "../magicsh/jobs/notices.rkt"
         "../magicsh/app/input-pump.rkt"
         "../magicsh/app/snapshot-ops.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(test-case "one-shot input pump arms and consumes"
  (define count 0)
  (define p (make-input-pump (λ () (set! count (add1 count)) count)))
  (check-equal? count 0)
  (input-pump-arm! p)
  (sync (input-pump-evt p))
  (check-equal? (input-pump-take! p) 1)
  (input-pump-arm! p)
  (sync (input-pump-evt p))
  (check-equal? (input-pump-take! p) 2)
  (check-equal? count 2)
  (input-pump-stop! p))

(test-case "job notice tracker emits Done once and prunes"
  (define jr (make-job-runtime))
  (define tr (make-job-notice-tracker))
  (define job1 (runtime-add-job! jr 100 '() "sleep 1" 'done 0))
  (define tr1 (job-notice-tracker-sync tr jr))
  (define-values (tr2 notices1) (job-notice-tracker-poll tr1 jr))
  (check-equal? (length notices1) 1)
  (check-true (regexp-match? #rx"Done.*sleep 1" (car notices1)))
  (check-equal? (runtime-jobs-list jr) '())
  (define-values (_tr3 notices2) (job-notice-tracker-poll tr2 jr))
  (check-equal? notices2 '()))

(define (make-real-test-ui profile)
  (define values-log (box '()))
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define cfg0 (config-env-set-exported-var default-config-env "BASE" "1"))
  (define sess0
    (make-session
     #:config-env cfg0
     #:runtime-env (initial-runtime-env #:cwd "/work" #:env (hash "PATH" "/bin"))
     #:racket-context (make-racket-context)
     #:host (make-host (λ (_argv _env _cwd _io) 0))
     #:io io))
  (define (run-source* sess source)
    (define-values (cap-io read-lines)
      (make-error-capturing-io (session-io sess)))
    (define-values (s st fx)
      (session-run-source sess source #:io cap-io))
    (values s st (effects-shell-exit-code fx) (read-lines)))
  (define (run-sexp* sess source)
    (define-values (cap-io read-lines)
      (make-error-capturing-io (session-io sess)))
    (define-values (s st vals fx)
      (session-eval-sexp sess source #:io cap-io))
    (values s st vals (effects-shell-exit-code fx) (read-lines)))
  (define caps
    (make-ui-capabilities
     #:run-source run-source*
     #:run-sexp run-sexp*
     #:print-values! (λ (vs) (set-box! values-log
                                       (cons vs (unbox values-log))))
     #:query-cursor (λ () (values #t 0 0))
     #:commit-line! (λ () (void))
     #:scroll-up! (λ (n) (void))
     #:save-snapshot! save-session-snapshot!
     #:load-snapshot! load-session-snapshot!
     #:docs-submit (λ (_req) (void))
     #:docs-drain (λ () '())
     #:docs-ready (λ () (never-evt))
     #:docs-stop (λ () (void))))
  (define ctx (make-ui-context sess0 profile caps))
  (define st0 (make-default-ui-state profile #:rows 12 #:cols 60 #:cwd "/work"))
  (values st0 ctx out err values-log))

(test-case "headless UI executes shell commands through real session"
  (define-values (st0 ctx out err _vl)
    (make-real-test-ui default-display-profile))
  (define st1 (type-text st0 ctx "echo hi"))
  (define-values (st2 ctx2 exit2) (ui-submit st1 ctx))
  (check-false exit2)
  (check-equal? (get-output-string out) "hi\n")
  (check-equal? (get-output-string err) "")
  (check-equal? (input-view-text (ui-state-input st2)) "")
  (check-equal? (runtime-env-cwd (session-runtime-env (ui-context-session ctx2)))
                "/work"))

(test-case "headless UI export changes config-env"
  (define-values (st0 ctx _out _err _vl)
    (make-real-test-ui default-display-profile))
  (define-values (st1 ctx1 _e1)
    (ui-submit (type-text st0 ctx "export X=1") ctx))
  (check-equal? (config-env-var (session-config-env (ui-context-session ctx1)) "X")
                "1")
  (check-true (config-env-exported? (session-config-env (ui-context-session ctx1))
                                   "X"))
  (define diff (session-config-diff (ui-context-session ctx1)))
  (check-not-false (member "X" (config-diff-added-vars diff))))

(test-case "headless s-exp submit threads config/runtime through session"
  (define-values (st0 ctx _out _err vl)
    (make-real-test-ui default-display-profile))
  (define-values (st1 ctx1 _e1)
    (ui-handle-key st0 ctx #\t (tui:mods #t #f #f)))
  (check-equal? (input-view-mode (ui-state-input st1)) 'sexp)
  (define st2 (type-text st1 ctx1 "(sh-run (sh-cmd \"export\" \"Y=2\"))"))
  (define-values (st3 ctx3 exit3) (ui-submit st2 ctx1))
  (check-false exit3)
  (check-equal? (config-env-var (session-config-env (ui-context-session ctx3)) "Y")
                "2")
  (check-true (config-env-exported? (session-config-env (ui-context-session ctx3))
                                   "Y"))
  (check-equal? (input-view-text (ui-state-input st3)) "")
  (check-true (pair? (unbox vl))))

(test-case "headless UI shell stderr becomes notices window"
  (define-values (st0 ctx _out err _vl)
    (make-real-test-ui default-display-profile))
  (define-values (st1 ctx1 exit1)
    (ui-submit (type-text st0 ctx "cd /no/such/dir") ctx))
  (check-false exit1)
  (check-true (ui-notices-open? st1))
  (define notices (ui-state-notices st1))
  (check-equal? (length notices) 1)
  (check-true (string-contains? (car notices) "No such directory"))
  ;; stderr is still forwarded to the terminal error port as before
  (check-true (regexp-match? #rx"No such directory" (get-output-string err)))
  (check-true (string-contains? (screen-text (ui-render st1 ctx1))
                                "No such directory")))

(test-case "headless UI s-exp runtime error becomes notices window"
  (define-values (st0 ctx _out _err _vl)
    (make-real-test-ui default-display-profile))
  (define-values (st1 ctx1 _e1)
    (ui-handle-key st0 ctx #\t (tui:mods #t #f #f)))
  (define-values (st2 ctx2 exit2)
    (ui-submit (type-text st1 ctx1 "(error \"boom\")") ctx1))
  (check-false exit2)
  (check-true (ui-notices-open? st2))
  (check-true (string-contains? (string-join (ui-state-notices st2) "\n")
                                "boom"))
  (check-true (string-contains? (screen-text (ui-render st2 ctx2)) "boom")))

(test-case "headless UI shell exit returns exit code"
  (define-values (st0 ctx _out _err _vl)
    (make-real-test-ui default-display-profile))
  (define-values (_st _ctx exit2)
    (ui-submit (type-text st0 ctx "exit 7") ctx))
  (check-equal? exit2 7))

(test-case "headless UI notice updates state"
  (define-values (st0 ctx _out _err _vl)
    (make-real-test-ui default-display-profile))
  (define st1 (ui-notice st0 '("Done sleep 1")))
  (check-equal? (ui-state-notices st1) '("Done sleep 1"))
  ;; notices project into the hidden-by-default notices window
  (check-true (string-contains? (screen-text (ui-render st1 ctx))
                                "Done sleep 1")))
