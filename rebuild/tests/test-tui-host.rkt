#lang racket

;;; Headless tests for D2 TUI host pieces: event conversion, one-shot input
;;; pump, explicit job-notice tracker, and the display effect interpreter.

(require rackunit
         racket/list
         racket/port
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/racket-context.rkt"
         "../magicsh/editor/state.rkt"
         "../magicsh/ui/buoy/state.rkt"
         "../magicsh/ui/display-profile.rkt"
         "../magicsh/ui/display-event.rkt"
         "../magicsh/ui/display-effect.rkt"
         "../magicsh/ui/surface.rkt"
         "../magicsh/ui/display-host.rkt"
         "../magicsh/ui/repl-surface.rkt"
         "../magicsh/ui/buoy-surface.rkt"
         "../magicsh/repl/state.rkt"
         "../magicsh/jobs/table.rkt"
         "../magicsh/jobs/notices.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/session.rkt"
         "../magicsh/app/input-pump.rkt"
         "../magicsh/app/effects.rkt"
         "../magicsh/app/tui-loop.rkt")

(test-case "tui events convert to display events"
  (define kev (tui:key-event #\a (tui:mods #t #f #f)))
  (define dev (tui-event->display-event kev))
  (check-true (key-press? dev))
  (check-equal? (key-press-key dev) #\a)
  (check-true (equal? (key-press-mods dev) (tui:mods #t #f #f)))
  (define pev (tui:paste-event #"hello" "hello"))
  (define pdev (tui-event->display-event pev))
  (check-true (text-input? pdev))
  (check-equal? (text-input-text pdev) "hello")
  (define rev (tui:resize-event 30 100))
  (define rdev (tui-event->display-event rev))
  (check-true (resize-event? rdev))
  (check-equal? (resize-event-rows rdev) 30)
  (check-equal? (resize-event-cols rdev) 100)
  (check-false (tui-event->display-event (tui:null-event))))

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
  (job-notice-tracker-sync! tr jr)
  (define notices1 (job-notice-tracker-poll! tr jr))
  (check-equal? (length notices1) 1)
  (check-true (regexp-match? #rx"Done.*sleep 1" (car notices1)))
  (check-equal? (runtime-jobs-list jr) '())
  (check-equal? (job-notice-tracker-poll! tr jr) '()))

(define (make-memory-io)
  (define out (open-output-string))
  (define err (open-output-string))
  (values (io-ports (open-input-string "") out err) out err))

(test-case "headless rich surface executes shell command effects"
  (define tmp (path->string (make-temporary-file "magicsh-tui-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define-values (io cmd-out cmd-err) (make-memory-io))
      (define profile default-display-profile)
      (define sess0
        (make-session
         #:config-env default-config-env
         #:runtime-env (initial-runtime-env
                        #:cwd tmp
                        #:env (hash "PATH" "/usr/bin:/bin" "HOME" tmp))
         #:racket-context (make-racket-context)
         #:display-profile profile
         #:host (make-host (λ (_argv _env _cwd _io) 127))
         #:io io))
      (define ops-port (open-output-string))
      (define dhost (default-display-host ops-port))
      (define query-count 0)
      (define runtime
        (make-ui-runtime
         #:run-command (λ (sess source mode)
                         (define-values (s st _fx) (session-run-source sess source))
                         (values s st))
         #:run-sexp (λ (sess source)
                      (define-values (s st vals _fx) (session-eval-sexp sess source))
                      (values s st vals))
         #:write-ops (λ (ops) ((display-host-write-ops! dhost) ops))
         #:flush (λ () ((display-host-flush! dhost)))
         #:query-cursor (λ ()
                          (set! query-count (add1 query-count))
                          (values #t 0 0))))
      (define surface
        (make-buoy-surface
         #:state (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60)
         #:profile profile))
      (define state0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
      (define-values (st1 sess1 exit1 wrote1)
        (apply-ui-event runtime surface state0 sess0 (text-input "echo hi")))
      (check-false exit1)
      (define-values (st2 sess2 exit2 wrote2)
        (apply-ui-event runtime surface st1 sess1 (key-press/spec "enter")))
      (check-false exit2)
      (check-equal? (get-output-string cmd-out) "hi\n")
      (check-equal? (get-output-string cmd-err) "")
      (check-true (> query-count 0))
      ;; command-finished -> query-cursor -> cursor-result resets input
      (define input
        (editor-text (buoy-editor (repl-state-buoy
                                   (buoy-surface-state-repl st2)))))
      (check-equal? input ""))
    (λ () (delete-directory/files tmp))))

(test-case "headless rich surface executes s-exp effects and updates session"
  (define tmp (path->string (make-temporary-file "magicsh-tui-sexp-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define-values (io _out err) (make-memory-io))
      (define profile default-display-profile)
      (define sess0
        (make-session
         #:config-env default-config-env
         #:runtime-env (initial-runtime-env
                        #:cwd tmp
                        #:env (hash "PATH" "/usr/bin:/bin" "HOME" tmp))
         #:racket-context (make-racket-context)
         #:display-profile profile
         #:host (make-host (λ (_argv _env _cwd _io) 127))
         #:io io))
      (define ops-port (open-output-string))
      (define dhost (default-display-host ops-port))
      (define runtime
        (make-ui-runtime
         #:run-command (λ (sess source mode)
                         (define-values (s st _fx) (session-run-source sess source))
                         (values s st))
         #:run-sexp (λ (sess source)
                      (define-values (s st vals _fx) (session-eval-sexp sess source))
                      (values s st vals))
         #:write-ops (λ (ops) ((display-host-write-ops! dhost) ops))
         #:flush (λ () ((display-host-flush! dhost)))
         #:query-cursor (λ () (values #t 0 0))))
      (define surface
        (make-buoy-surface
         #:state (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60)
         #:profile profile))
      (define state0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
      (define-values (st1 sess1 _e1 _w1)
        (apply-ui-event runtime surface state0 sess0 (toggle-mode-event)))
      (check-equal? (buoy-input-mode (repl-state-buoy (buoy-surface-state-repl st1)))
                    'sexp)
      (define-values (st2 sess2 _e2 _w2)
        (apply-ui-event runtime surface st1 sess1
                        (text-input "(sh-run (sh-cmd \"export\" \"X=1\"))")))
      (define-values (st3 sess3 exit3 _w3)
        (parameterize ([current-output-port (open-output-string)])
          (apply-ui-event runtime surface st2 sess2 (key-press/spec "enter"))))
      (check-false exit3)
      (check-equal? (config-env-var (session-config-env sess3) "X") "1")
      (check-true (config-env-exported? (session-config-env sess3) "X"))
      (check-equal? (editor-text (buoy-editor (repl-state-buoy
                                               (buoy-surface-state-repl st3))))
                    ""))
    (λ () (delete-directory/files tmp))))

(test-case "display effect interpreter handles notice/exit effects"
  (define tmp (path->string (make-temporary-file "magicsh-tui-fx-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define-values (io _out _err) (make-memory-io))
      (define profile default-display-profile)
      (define sess0
        (make-session
         #:config-env default-config-env
         #:runtime-env (initial-runtime-env
                        #:cwd tmp
                        #:env (hash "PATH" "/usr/bin:/bin" "HOME" tmp))
         #:racket-context (make-racket-context)
         #:display-profile profile
         #:host (make-host (λ (_argv _env _cwd _io) 127))
         #:io io))
      (define ops-port (open-output-string))
      (define dhost (default-display-host ops-port))
      (define runtime
        (make-ui-runtime
         #:run-command (λ (sess _source _mode) (values sess 0))
         #:run-sexp (λ (sess _source) (values sess 0 '()))
         #:write-ops (λ (ops) ((display-host-write-ops! dhost) ops))
         #:flush (λ () ((display-host-flush! dhost)))
         #:query-cursor (λ () (values #t 0 0))))
      (define surface
        (make-buoy-surface
         #:state (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60)
         #:profile profile))
      (define state0 (make-buoy-surface-state #:profile profile #:rows 12 #:cols 60))
      (define-values (st1 sess1 exit1 wrote1)
        (interpret-ui-effects runtime surface state0 sess0
                              (list (notice-effect '("HELLO-NOTICE"))
                                    (exit-effect 7))))
      (check-equal? exit1 7)
      (check-true wrote1)
      (check-true (regexp-match? #rx"HELLO-NOTICE"
                                 (get-output-string ops-port))))
    (λ () (delete-directory/files tmp))))
