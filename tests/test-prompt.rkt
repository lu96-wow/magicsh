#lang racket

;;; Tests for magicsh prompt generator functions:
;;;   * prompt-context helpers and combinators
;;;   * racket-context prompt registry
;;;   * boot-r set-shell-prompt!/set-repl-prompt! integration
;;;   * prompt-run/string shell s-expression capture
;;;   * generator failure fallback

(require rackunit
         racket/date
         racket/file
         racket/port
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/session.rkt"
         "../magicsh/prompt.rkt"
         "../magicsh/app/startup-config.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/profile/profile-view.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/render/styled.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (make-temp-dir)
  (define dir
    (build-path (find-system-path 'temp-dir)
                (format "magicsh-prompt-~a-~a"
                        (current-milliseconds) (random 1000000))))
  (make-directory* dir)
  dir)

(define (write-file path text)
  (call-with-output-file path
    (λ (out) (display text out))
    #:exists 'truncate))

(define (make-test-session #:cwd [cwd "/work/sub"])
  (define out (open-output-string))
  (define err (open-output-string))
  (make-session
   #:config-env default-config-env
   #:runtime-env (initial-runtime-env
                  #:cwd cwd
                  #:env (hash "HOME" "/work"
                              "USER" "me"
                              "HOSTNAME" "box"))
   #:racket-context (make-racket-context)
   #:host (make-host (λ (_argv _env _cwd _io) 0))
   #:io (io-ports (open-input-string "") out err)))

(define (make-ui-from-session sess profile)
  (define caps
    (make-ui-capabilities
     #:run-source
     (λ (s source)
       (define-values (s* status fx) (session-run-source s source))
       (values s* status #f '()))
     #:run-repl
     (λ (s source)
       (define-values (s* status vals fx) (session-eval-repl s source))
       (values s* status vals #f '()))
     #:print-values! (λ (_vs) (void))
     #:query-cursor (λ () (values #t 0 0))
     #:commit-line! (λ () (void))
     #:scroll-up! (λ (_n) (void))
     #:save-snapshot! (λ (s _p) (values s ""))
     #:load-snapshot! (λ (s _p) (values s ""))
     #:docs-submit (λ (_req) (void))
     #:docs-drain (λ () '())
     #:docs-ready (λ () (never-evt))
     #:docs-stop (λ () (void))))
  (define ctx (make-ui-context sess profile caps))
  (define st (make-default-ui-state profile
                                    #:session sess
                                    #:rows 12 #:cols 80
                                    #:cwd (runtime-env-cwd (session-runtime-env sess))))
  (values st ctx))

(test-case "prompt context helpers and combinators are pure"
  (define cfg (config-env-set-var default-config-env "TAG" "abc"))
  (define rt (initial-runtime-env
              #:cwd "/home/me/work"
              #:previous-cwd "/home/me"
              #:status 7
              #:env (hash "HOME" "/home/me"
                          "USER" "me"
                          "HOSTNAME" "box")))
  (define ctx
    (prompt-context 'shell "/home/me/work" "/home/me" 7 "magicsh"
                    "me" "box" (seconds->date 0 #f)
                    cfg rt #f #f))
  (check-equal? (prompt-cwd ctx) "/home/me/work")
  (check-equal? (prompt-cwd-short ctx) "~/work")
  (check-equal? (prompt-cwd-base ctx) "work")
  (check-equal? (prompt-previous-cwd-short ctx) "~")
  (check-equal? (prompt-status ctx) 7)
  (check-equal? (prompt-mode ctx) 'shell)
  (check-equal? (prompt-shell-name ctx) "magicsh")
  (check-equal? (prompt-user ctx) "me")
  (check-equal? (prompt-host ctx) "box")
  (check-equal? (prompt-var ctx "TAG") "abc")
  (check-equal? (prompt-var ctx "MISSING" "fallback") "fallback")
  (check-equal? (prompt-now ctx) "1970-01-01 00:00:00")
  (check-equal? ((prompt-text "x") ctx) "x")
  (check-equal? ((prompt-concat (prompt-text "[") prompt-cwd-base
                               (prompt-text "]")) ctx)
                "[work]")
  (check-equal? ((prompt-join ":" prompt-user prompt-host) ctx) "me:box")
  (check-equal? ((prompt-if (λ (c) (= (prompt-status c) 0))
                            (prompt-text "ok") (prompt-text "bad")) ctx)
                "bad")
  (check-equal? ((prompt-when (λ (c) (> (prompt-status c) 0))
                              (prompt-map (λ (n) (format "!~a" n))
                                          prompt-status)) ctx)
                "!7")
  (check-equal? ((prompt-wrap "<" ">" prompt-host) ctx) "<box>")
  (check-equal? ((prompt-format "~a@~a" prompt-user prompt-host) ctx)
                "me@box"))

(test-case "prompt generators are stored in racket-context runtime cache"
  (define rctx (make-racket-context))
  (check-false (prompt-generator-ref rctx 'shell))
  (define gen (λ (ctx) (prompt-cwd ctx)))
  (check-true (prompt-generator? gen))
  (prompt-generator-set! rctx 'shell gen)
  (check-equal? (prompt-generator-ref rctx 'shell) gen)
  (check-false (prompt-generator-ref rctx 'repl))
  (prompt-generator-clear! rctx 'shell)
  (check-false (prompt-generator-ref rctx 'shell))
  (check-exn exn?
             (λ () (prompt-generator-set! rctx 'bad gen))))

(test-case "boot-r prompt generators drive shell/repl prompts and update on state"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file (boot-path dir) "export PROMPT_TAG=tag\n")
      (write-file
       (boot-r-path dir)
       (string-append
        "(define my-shell-prompt\n"
        "  (prompt-format \"~a|~a|~a|~a|~a $ \"\n"
        "                 prompt-user prompt-host prompt-cwd-short\n"
        "                 prompt-status (lambda (c) (prompt-var c \"PROMPT_TAG\"))))\n"
        "(set-shell-prompt! my-shell-prompt)\n"
        "(set-repl-prompt! (prompt-format \"R:~a:~a> \" prompt-mode prompt-cwd-base))\n"))
      (define sess0 (make-test-session))
      (define-values (sess1 _result)
        (load-startup-config sess0 #:config-dir dir))
      (define-values (st0 ctx0) (make-ui-from-session sess1 default-display-profile))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st0)))
                    "me|box|~/sub|0|tag $ ")

      ;; C-t switches to repl and uses the repl generator.
      (define-values (st1 ctx1 _e1)
        (ui-handle-key st0 ctx0 #\t ctrl-mods))
      (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st1)))
                    "R:repl:sub> ")

      ;; Back to shell, run a failing command: prompt status updates.
      (define-values (st2 ctx2 _e2)
        (ui-handle-key st1 ctx1 #\t ctrl-mods))
      (define st3 (type-text st2 ctx2 "false"))
      (define-values (st4 ctx4 _e4)
        (ui-submit st3 ctx2))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st4)))
                    "me|box|~/sub|1|tag $ ")

      ;; cd changes cwd and prompt reflects it.
      (define st5 (type-text st4 ctx4 "cd /tmp"))
      (define-values (st6 _ctx6 _e6)
        (ui-submit st5 ctx4))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st6)))
                    "me|box|/tmp|0|tag $ "))

    (λ () (delete-directory/files dir))))

(test-case "prompt-run/string captures shell s-expression stdout"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file
       (boot-r-path dir)
       (string-append
        "(require racket/string)\n"
        "(define (my-prompt ctx)\n"
        "  (string-append \"G[\"\n"
        "                 (string-trim (prompt-run/string ctx (sh-cmd \"echo\" \"main\")))\n"
        "                 \"] \"))\n"
        "(set-shell-prompt! my-prompt)\n"))
      (define sess0 (make-test-session))
      (define-values (sess1 _result)
        (load-startup-config sess0 #:config-dir dir))
      (define-values (st0 _ctx0) (make-ui-from-session sess1 default-display-profile))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st0)))
                    "G[main] "))
    (λ () (delete-directory/files dir))))

(test-case "broken prompt generator falls back to the default prompt"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file
       (boot-r-path dir)
       "(set-shell-prompt! (lambda (ctx) (error \"prompt boom\")))\n")
      (define sess0 (make-test-session))
      (define-values (sess1 _result)
        (load-startup-config sess0 #:config-dir dir))
      (define-values (st0 _ctx0) (make-ui-from-session sess1 default-display-profile))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st0)))
                    "magicsh:/work/sub $ "))
    (λ () (delete-directory/files dir))))

(test-case "non-string prompt generator output also falls back"
  (define dir (make-temp-dir))
  (dynamic-wind
    void
    (λ ()
      (write-file
       (boot-r-path dir)
       "(set-shell-prompt! (lambda (ctx) 123))\n")
      (define sess0 (make-test-session))
      (define-values (sess1 _result)
        (load-startup-config sess0 #:config-dir dir))
      (define-values (st0 _ctx0) (make-ui-from-session sess1 default-display-profile))
      (check-equal? (styled-line-text (input-view-prompt-line (ui-state-input st0)))
                    "magicsh:/work/sub $ "))
    (λ () (delete-directory/files dir))))
