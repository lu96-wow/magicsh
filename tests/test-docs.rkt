#lang racket

;;; Tests for the docs application:
;;;   * pure target resolution (shell command / repl identifier)
;;;   * pure docs model (preview / history / lock / failure fallback)
;;;   * docs window projection + async request/result flow through UI API
;;;   * local builtin/sh-def docs complete synchronously; external/Racket async

(require rackunit
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/session.rkt"
         "../magicsh/app/docs-runtime.rkt"
         "../magicsh/os/linux/helper-process.rkt"
         "../magicsh/os/linux/child-manager.rkt"
         "../magicsh/os/linux/signal.rkt"
         "../magicsh/docs/model.rkt"
         "../magicsh/docs/protocol.rkt"
         "../magicsh/docs/target.rkt"
         "../magicsh/env/command-spec.rkt"
         "../magicsh/docs/command-docs.rkt"
         "../magicsh/docs/text.rkt"
         "../magicsh/project-docs/catalog.rkt"
         "../magicsh/project-docs/source.rkt"
         "../magicsh/docs/man.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/window.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/stack.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/apps/docs.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (press st ctx key mods)
  (define-values (s c e) (ui-handle-key st ctx key mods))
  (values s c e))

;; C-x d is the two-key docs query command.
(define (query-docs st ctx)
  (define-values (s1 c1 _e1) (press st ctx #\x ctrl-mods))
  (define-values (s2 c2 e2) (press s1 c1 #\d no-mods))
  (values s2 c2 e2))

(define (clear-input-text st)
  (ui-state-set-input-view-text st ""))

;; ── pure target resolution ────────────────────────────────────────────

(test-case "shell target resolves command word and local/async kind"
  (define cfg
    (config-env-bind-shell-command
     (config-env-define-sh default-config-env '(greet who)
                           '(sh-cmd "echo" who))
     "greet-who" 'greet))
  (define t-ls (docs-target-at 'shell "ls -l" 1 cfg '()))
  (check-equal? (doc-target-name t-ls) "ls")
  (check-equal? (doc-target-kind t-ls) 'external)
  (check-false (doc-target-local-lines t-ls))
  (check-equal? (docs-target-query-name t-ls) "ls")

  ;; pipe segment command is resolved instead of the first command
  (define line "echo hi | grep x")
  (define t-grep (docs-target-at 'shell line (string-length line) cfg '()))
  (check-equal? (doc-target-name t-grep) "grep")
  (check-equal? (doc-target-kind t-grep) 'external)

  ;; leading variable assignment is skipped
  (define t-assign (docs-target-at 'shell "FOO=1 ls -a" 8 cfg '()))
  (check-equal? (doc-target-name t-assign) "ls")

  ;; builtin gets synchronous local docs
  (define t-echo (docs-target-at 'shell "echo hi" 2 cfg '()))
  (check-equal? (doc-target-kind t-echo) 'builtin)
  (check-true (pair? (doc-target-local-lines t-echo)))
  (check-true (string-contains? (car (doc-target-local-lines t-echo)) "echo"))

  ;; shell binding to a sh-def resolves locally (definition source)
  (define t-greet (docs-target-at 'shell "greet-who bob" 2 cfg '()))
  (check-equal? (doc-target-kind t-greet) 'sh-def)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-greet) "\n")
               "define-sh")))

(test-case "repl target resolves identifier, local defs and library docs"
  (define cfg
    (config-env-define-sh default-config-env '(twice x)
                          '(sh-cmd "echo" x)))
  (define line "(string-append a b)")
  (define t-sa (docs-target-at 'repl line 3 cfg '()))
  (check-equal? (doc-target-name t-sa) "string-append")
  (check-equal? (doc-target-kind t-sa) 'racket-library)
  (check-false (doc-target-local-lines t-sa))
  (check-not-false (member 'racket/base (hash-ref (doc-target-meta t-sa) 'modules)))

  ;; static magicsh repl API docs are local
  (define t-shcmd (docs-target-at 'repl "(sh-cmd \"echo\")" 3 cfg '()))
  (check-equal? (doc-target-name t-shcmd) "sh-cmd")
  (check-equal? (doc-target-kind t-shcmd) 'repl-builtin)
  (check-true (pair? (doc-target-local-lines t-shcmd)))

  ;; local define-sh symbol resolves locally
  (define t-twice (docs-target-at 'repl "(twice 2)" 3 cfg '()))
  (check-equal? (doc-target-kind t-twice) 'sh-def)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-twice) "\n")
               "twice")))

(test-case "project docs cover all builtins, repl API and topics in English"
  (define (has-cjk? s)
    (for/or ([ch (in-string s)])
      (let ([n (char->integer ch)])
        (and (>= n #x4e00) (<= n #x9fff)))))
  ;; Every default builtin has real project documentation (no fallback line).
  (for ([p (in-list (hash->list (config-env-command-defs default-config-env)))])
    (define spec (cdr p))
    (when (and (command-spec? spec) (eq? (command-spec-kind spec) 'builtin))
      (define lines (command-spec-local-lines spec))
      (check-true (pair? lines))
      (define text (string-join lines "\n"))
      (check-false (string-contains? text "no detailed documentation"))
      (check-false (has-cjk? text))))
  ;; Every advertised repl/project API name has a catalog entry.
  (check-not-equal? (project-api-names) '())
  (for ([name (in-list (project-api-names))])
    (define lines (repl-builtin-doc-lines name))
    (check-true (and (pair? lines) #t))
    (check-false (has-cjk? (string-join lines "\n"))))
  ;; Every project topic page is populated and English-only.
  (check-not-equal? (project-topic-names) '())
  (for ([name (in-list (project-topic-names))])
    (define lines (project-topic-doc-lines name))
    (check-true (and (pair? lines) #t))
    (check-false (has-cjk? (string-join lines "\n"))))
  ;; Missing builtins still get a safe fallback, and builtin docs-ids are complete.
  (check-not-false (member "type" (builtin-doc-ids)))
  (check-true (string-contains?
               (string-join (builtin-doc-lines 'echo) "\n")
               "single spaces")))

(test-case "API docs follow Racket-style sections and include worked examples"
  (define (lines-of name) (string-join (repl-builtin-doc-lines name) "\n"))
  ;; Public API entries use Signature / Contract + Documentation like Racket docs.
  (for ([name '("define-sh" "bind-shell-command" "sh-cmd" "sh-parse"
                "sh-quote" "sh-run" "env-add" "env-use" "config-env-snapshot"
                "sh-def-value")])
    (define text (lines-of name))
    (check-true (string-contains? text section-contract))
    (check-true (string-contains? text section-docs))
    (check-false (string-contains? text "── Description ──")))
  ;; Complex cooperating APIs carry built-in examples and see-also links.
  (for ([name '("define-sh" "sh-parse" "sh-quote" "sh-run" "env-add"
                "env-use" "env-define-sh" "sh-def-value")])
    (define text (lines-of name))
    (check-true (string-contains? text section-examples))
    (check-true (string-contains? text section-see-also)))
  ;; Builtins use Usage + Documentation in the same general doc layout.
  (define echo-text (string-join (builtin-doc-lines 'echo) "\n"))
  (check-true (string-contains? echo-text section-usage))
  (check-true (string-contains? echo-text section-docs))
  ;; Project topic pages also expose examples for working configurations.
  (define env-topic (string-join (project-topic-doc-lines "magicsh-env") "\n"))
  (check-true (string-contains? env-topic section-examples))
  (define startup-topic
    (string-join (project-topic-doc-lines "magicsh-startup") "\n"))
  (check-true (string-contains? startup-topic section-examples)))

(test-case "project docs are separate from Racket docs lookup"
  ;; Shell project entities resolve locally through project docs.
  (define t-type (docs-target-at 'shell "type ls" 2 default-config-env '()))
  (check-equal? (doc-target-kind t-type) 'builtin)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-type) "\n")
               "Report how each NAME resolves"))
  ;; Project topic pages resolve locally in shell and repl modes.
  (define t-keys (docs-target-at 'shell "magicsh-keys" 4 default-config-env '()))
  (check-equal? (doc-target-kind t-keys) 'project-topic)
  (check-true (pair? (doc-target-local-lines t-keys)))
  ;; Project repl API is local project docs, while Racket identifiers still
  ;; route to the Racket documentation source.
  (define t-env (docs-target-at 'repl "(env-add e1 e2)" 3 default-config-env '()))
  (check-equal? (doc-target-kind t-env) 'repl-builtin)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-env) "\n")
               "Right-biased overlay"))
  (define t-sh-and (docs-target-at 'repl "(sh-and a b)" 3 default-config-env '()))
  (check-equal? (doc-target-kind t-sh-and) 'repl-builtin)
  (define t-parse (docs-target-at 'repl "(sh-parse \"echo hi\")" 3 default-config-env '()))
  (check-equal? (doc-target-kind t-parse) 'repl-builtin)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-parse) "\n")
               "(sh-parse source arg ...)"))
  (define t-racket (docs-target-at 'repl "(string-append a b)" 3 default-config-env '()))
  (check-equal? (doc-target-kind t-racket) 'racket-library)
  (check-false (doc-target-local-lines t-racket)))

(test-case "docs protocol constructs/validates typed requests and results"
  (define req
    (make-docs-request #:id 7
                       #:service 'man
                       #:name "ls"
                       #:query-name "ls"
                       #:target-kind 'external
                       #:source 'shell
                       #:modules '()))
  (check-true (docs-request? req))
  (check-equal? (docs-request-id req) 7)
  (check-equal? (hash->docs-request (docs-request->hash req)) req)
  (check-equal? (wire->docs-request (docs-request-wire req)) req)
  (check-equal? (coerce-docs-request 'test (docs-request->hash req)) req)
  (check-exn exn:fail?
             (lambda ()
               (make-docs-request #:id "bad" #:service 'man #:name "ls"
                                  #:target-kind 'external #:source 'shell)))
  (check-exn exn:fail?
             (lambda ()
               (make-docs-request #:id 1 #:service 'local #:name "ls"
                                  #:target-kind 'external #:source 'shell)))
  (check-exn exn:fail?
             (lambda ()
               (make-docs-request #:id 1 #:service 'man #:name ""
                                  #:target-kind 'external #:source 'shell)))
  (check-exn exn:fail?
             (lambda () (hash->docs-request (hash 'id 1))))
  (check-exn exn:fail?
             (lambda () (wire->docs-request '(docs-request))))

  (define res
    (make-docs-result 7 'ok "ls" 'external 'shell
                      '("ls" "NAME") (hash 'service 'man)))
  (check-true (docs-result? res))
  (check-equal? (list->docs-result (docs-result->list res)) res)
  (check-exn exn:fail?
             (lambda ()
               (make-docs-result 7 'bad "ls" 'external 'shell '() (hash))))
  (check-exn exn:fail?
             (lambda ()
               (make-docs-result 7 'ok "ls" 'external 'shell '("ok" 1)
                                 (hash))))
  (check-exn exn:fail?
             (lambda ()
               (list->docs-result '(docs-result 1 ok "ls" external shell
                                              (not-a-list) (hash))))))

;; ── pure docs model ───────────────────────────────────────────────────

(test-case "docs model history, lock and pending fallback"
  (define e1 (docs-make-entry "echo" 'builtin 'shell
                              '("echo" "── Usage ──" "echo hi")))
  (define ps1 (docs-history-add (docs-state-set-open empty-docs-state #t) e1))
  (check-equal? (docs-state-name ps1) "echo")
  (check-equal? (docs-state-index ps1) 0)
  (check-true (eq? (docs-entry-faces (docs-current-entry ps1))
                   (docs-state-faces ps1)))

  ;; preview saves previous display; failure restores it
  (define ps2 (docs-state-with-request
               (docs-state-set-preview ps1 '("ls" "── man 1 ──" "(loading…)"))
               7 "ls" 'manual))
  (check-equal? (docs-state-request-id ps2) 7)
  (check-true (docs-state-pending-display? ps2))
  (define ps3 (docs-state-fail-query ps2
                                     '("ls" "── man 1 ──" "No man(1) page found for ls.")))
  (check-equal? (docs-state-name ps3) "echo")
  (check-equal? (docs-state-request-id ps3) #f)
  (check-false (docs-state-pending-display? ps3))

  ;; adding a second entry and stepping history
  (define e2 (docs-make-entry "ls" 'external 'shell
                              '("ls" "── man 1 ──" "LIST")))
  (define ps4 (docs-history-add ps3 e2 #t))
  (check-equal? (docs-state-index ps4) 1)
  (define-values (ps5 changed?) (docs-history-step ps4 -1))
  (check-true changed?)
  (check-equal? (docs-state-name ps5) "echo")
  (define-values (ps6 _changed? locked?) (docs-history-toggle-lock ps5))
  (check-true locked?)
  (check-true (docs-entry-locked? (docs-current-entry ps6)))

  ;; locked display is not replaced by an automatic/follow result
  (define ps7 (docs-state-with-request
               (docs-state-pending-silent ps6) 8 "other" 'follow))
  (check-equal? (docs-state-name ps7) "echo"))

;; ── UI integration: docs window projection + async lifecycle ──────────

(test-case "C-x d opens docs window; external query is async and result renders"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  ;; docs window is installed hidden by default
  (check-false (ui-docs-open? st0))
  (define st1 (type-text st0 ctx "ls"))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (define dw (bottom-stack-ref (ui-state-stack st2) 'docs))
  (check-true (window-visible? dw))
  (check-false (window-show-cursor? dw))
  (check-true (string-contains? (window-text dw) "ls"))
  (check-true (string-contains? (window-text dw) "loading"))
  ;; request submitted with kind man / query "ls"
  (define reqs
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'docs-submit)))
      (cadr x)))
  (check-equal? (length reqs) 1)
  (define req (car reqs))
  (check-equal? (docs-request-service req) 'man)
  (check-equal? (docs-request-query-name req) "ls")
  (define id (docs-request-id req))
  (check-equal? (docs-state-request-id (ui-state-docs st2)) id)

  ;; stale result with wrong id is ignored
  (define st-stale
    (ui-docs-receive st2 (docs-result 999 'ok "old" 'external 'shell
                                      '("old" "stale") (hash))))
  (check-true (string-contains?
               (window-text (bottom-stack-ref (ui-state-stack st-stale) 'docs))
               "loading"))

  ;; deliver async result
  (define result-lines
    (append '("ls" "── man 1 ──" "NAME" "ls - list directory contents")
            (for/list ([i (in-range 12)]) (format "detail ~a" i))))
  (define result-faces (docs-faces result-lines))
  (define st3
    (ui-docs-receive
     st2
     (docs-result id 'ok "ls" 'external 'shell
                  result-lines
                  (hash 'service 'man))))
  (define dw3 (bottom-stack-ref (ui-state-stack st3) 'docs))
  (check-true (string-contains? (window-text dw3) "list directory contents"))
  (check-equal? (hash-ref (window-meta dw3) 'line-faces) result-faces)
  (check-false (docs-state-request-id (ui-state-docs st3)))
  ;; renderer knows the docs roles / shows content
  (define scr (ui-render st3 ctx2))
  (check-true (string-contains? (screen-text scr) "list directory contents"))
  ;; docs is a bottom window above completion in focus order
  (define-values (st4 _c4 _e4) (ui-handle-key st3 ctx2 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st4) 'docs)
  ;; focused docs window shows no cursor (terminal cursor hidden).
  (check-false (screen-primary-cursor (ui-render st4 ctx2)))
  ;; PgDn scrolls docs view without editing document
  (define-values (st5 _c5 _e5) (ui-handle-key st4 ctx2 'pagedown no-mods))
  (define dw5 (bottom-stack-ref (ui-state-stack st5) 'docs))
  (check-true (> (window-top-line dw5) 0))
  (check-equal? (window-text dw5) (string-join result-lines "\n"))
  ;; C-g closes docs window and returns focus to input
  (define-values (st6 ctx6 _e6) (ui-handle-key st5 ctx2 #\g ctrl-mods))
  (check-false (ui-docs-open? st6))
  (check-equal? (ui-state-focus-id st6) 'input)
  (check-true (cursor? (screen-primary-cursor (ui-render st6 ctx6)))))

(test-case "C-d toggles docs window without querying"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st1 (type-text st0 ctx "echo hi"))
  (check-false (ui-docs-open? st1))
  (define-values (st2 ctx2 _e2) (press st1 ctx #\d ctrl-mods))
  (check-true (ui-docs-open? st2))
  (check-true (window-visible?
               (bottom-stack-ref (ui-state-stack st2) 'docs)))
  (check-equal? (docs-state-name (ui-state-docs st2)) "No docs yet")
  (check-false
   (for/or ([x (in-list (log-items log))])
     (and (pair? x) (eq? (car x) 'docs-submit))))
  (check-equal? (input-view-text (ui-state-input st2)) "echo hi")
  ;; Second C-d closes the window again; input is untouched.
  (define-values (st3 _c3 _e3) (press st2 ctx2 #\d ctrl-mods))
  (check-false (ui-docs-open? st3))
  (check-false (window-visible?
                (bottom-stack-ref (ui-state-stack st3) 'docs)))
  (check-equal? (ui-state-focus-id st3) 'input)
  (check-equal? (input-view-text (ui-state-input st3)) "echo hi")
  ;; Opening docs with C-d preserves transient completion (stackable windows).
  (define-values (st4 ctx4 _log4)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st5-typed (type-text st4 ctx4 "ec"))
  (define-values (st5 _ct _et) (press st5-typed ctx4 'tab no-mods))
  (check-true (ui-completion-open? st5))
  (define-values (st6 _c6 _e6) (press st5 ctx4 #\d ctrl-mods))
  (check-true (ui-docs-open? st6))
  (check-true (ui-completion-open? st6))
  (check-true (window-visible?
               (bottom-stack-ref (ui-state-stack st6) 'completion)))
  ;; Moving completion selection still drives docs follow while both are open.
  (define-values (st7 _c7 _e7) (press st6 ctx4 'down no-mods))
  (check-equal? (completion-state-index (ui-state-completion st7)) 1)
  (check-equal? (docs-state-name (ui-state-docs st7)) "echo"))

(test-case "global C-g closes docs from input without cancelling input"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  (define st1 (type-text st0 ctx "echo hi"))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (check-equal? (ui-state-focus-id st2) 'input)
  (check-equal? (docs-state-name (ui-state-docs st2)) "echo")
  ;; C-g is global docs-close: works while focus stays on the input line.
  (define-values (st3 _c3 _e3) (press st2 ctx2 #\g ctrl-mods))
  (check-false (ui-docs-open? st3))
  (check-equal? (ui-state-focus-id st3) 'input)
  (check-equal? (input-view-text (ui-state-input st3)) "echo hi"))

(test-case "C-x d queries cursor prefix even when completion is expanded"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60))
  (define st1-typed (type-text st0 ctx "e"))
  (define-values (st1 _ct _et) (press st1-typed ctx 'tab no-mods))
  (check-true (ui-completion-open? st1))
  ;; The first candidate is the typed prefix itself; C-x d still queries the
  ;; cursor prefix ("e") rather than the selected candidate.
  (define-values (st2 _c2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (check-false (ui-completion-open? st2))
  (define ds2 (ui-state-docs st2))
  (check-equal? (docs-state-name ds2) "e")
  (check-true (and (docs-state-request-id ds2) #t))
  (define reqs
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'docs-submit)))
      (cadr x)))
  (check-equal? (length reqs) 1)
  (check-equal? (docs-request-service (car reqs)) 'man)
  (check-equal? (docs-request-query-name (car reqs)) "e")
  ;; Unknown second key cancels C-x without inserting into the input.
  (define-values (st3 _c3 _e3) (press st1 ctx #\x ctrl-mods))
  (define-values (st4 _c4 _e4) (press st3 ctx #\a no-mods))
  (check-equal? (input-view-text (ui-state-input st4)) "e")
  (check-false (ui-docs-open? st4)))

(test-case "completion selection drives docs window only while docs is open"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60))
  ;; Open local docs with a full word (completion closed at exact match).
  (define st1 (type-text st0 ctx "echo"))
  (check-false (ui-completion-open? st1))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (check-equal? (docs-state-name (ui-state-docs st2)) "echo")
  ;; Re-open completion while docs is already open; moving selection follows
  ;; the candidate in follow mode.
  (define st3-typed (type-text (ui-state-set-input-view-text st2 "") ctx2 "e"))
  (define-values (st3 _ct _et) (press st3-typed ctx2 'tab no-mods))
  (check-true (ui-completion-open? st3))
  (define-values (st4a ctx4a _e4a) (press st3 ctx2 'down no-mods))
  (check-equal? (completion-state-index (ui-state-completion st4a)) 1)
  (check-equal? (docs-state-name (ui-state-docs st4a)) "echo")
  (define-values (st4 ctx4 _e4) (press st4a ctx4a 'down no-mods))
  (check-equal? (completion-state-index (ui-state-completion st4)) 2)
  (check-equal? (docs-state-name (ui-state-docs st4)) "eval")
  (check-true (ui-docs-open? st4))
  (check-equal? (ui-state-focus-id st4) 'input)
  ;; C-x d while completion owns focus still queries the input prefix "e"
  ;; (not the selected candidate) and returns focus to input.
  (define-values (st5 ctx5 _e5) (ui-focus-window st3 ctx2 'completion))
  (check-equal? (ui-state-focus-id st5) 'completion)
  (define-values (st6 _c6 _e6) (query-docs st5 ctx5))
  (check-true (ui-docs-open? st6))
  (check-false (ui-completion-open? st6))
  (check-equal? (docs-state-name (ui-state-docs st6)) "e")
  (check-true (and (docs-state-request-id (ui-state-docs st6)) #t))
  (check-equal? (ui-state-focus-id st6) 'input))

(test-case "repl completion C-x d queries cursor prefix not selected candidate"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60))
  (define-values (st1 _c1 _e1) (press st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (define st2-typed (type-text st1 ctx "string-a"))
  (check-false (ui-completion-open? st2-typed))
  (define st2 (fire-completion-timer st2-typed ctx))
  (check-true (ui-completion-open? st2))
  (check-equal? (completion-state-index (ui-state-completion st2)) 0)
  (define-values (st3 _c3 _e3) (query-docs st2 ctx))
  (check-true (ui-docs-open? st3))
  (define ds3 (ui-state-docs st3))
  ;; Candidate list has "string-append", but the cursor prefix is "string-a".
  (check-equal? (docs-state-name ds3) "string-a")
  (check-true (and (docs-state-request-id ds3) #t))
  (define reqs
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'docs-submit)))
      (cadr x)))
  (check-equal? (length reqs) 1)
  (define req (car reqs))
  (check-equal? (docs-request-service req) 'racket)
  (check-equal? (docs-request-query-name req) "string-a")
  (check-not-false (member 'racket/base (docs-request-modules req))))

(test-case "local builtin docs complete synchronously without async submit"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define st1 (type-text st0 ctx "echo hi"))
  (define-values (st2 _c2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (define ds (ui-state-docs st2))
  (check-equal? (docs-state-request-id ds) #f)
  (check-equal? (docs-state-name ds) "echo")
  (check-true (string-contains? (string-join (docs-state-lines ds) "\n")
                                "joined by single spaces"))
  (check-false
   (for/or ([x (in-list (log-items log))])
     (and (pair? x) (eq? (car x) 'docs-submit))))
  (check-false (docs-state-pending-display? ds)))

(test-case "repl C-x d submits Racket library lookup with candidate modules"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 14 #:cols 60))
  (define-values (st1 ctx1 _e1) (ui-handle-key st0 ctx #\t ctrl-mods))
  (define st2 (type-text st1 ctx1 "(string-append a b)"))
  ;; move cursor to the identifier: start initially at 0, type to end -> 18
  ;; place cursor at column 3 by moving left 15 times
  (define st3
    (for/fold ([s st2]) ([_ (in-range 15)])
      (define-values (s* _c _e) (ui-handle-key s ctx1 'left no-mods))
      s*))
  (define-values (st4 _c4 _e4) (query-docs st3 ctx1))
  (define ds (ui-state-docs st4))
  (check-equal? (docs-state-name ds) "string-append")
  (define reqs
    (for/list ([x (in-list (log-items log))]
               #:when (and (pair? x) (eq? (car x) 'docs-submit)))
      (cadr x)))
  (check-equal? (length reqs) 1)
  (define req (car reqs))
  (check-equal? (docs-request-service req) 'racket)
  (check-equal? (docs-request-query-name req) "string-append")
  (check-not-false (member 'racket/base (docs-request-modules req))))

(test-case "docs history navigation and locks through focused window keys"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 16 #:cols 60))
  ;; local builtin docs for echo and pwd create two history entries.
  ;; Set input directly so completion follow does not add extra history entries
  ;; as the default builtin list grows.
  (define st1 (ui-state-set-input-view-text st0 "echo"))
  (define-values (st2 c2 _e2) (query-docs st1 ctx))
  (define st3 (ui-state-set-input-view-text st2 "pwd"))
  (define-values (st4 c4 _e4) (query-docs st3 c2))
  (check-equal? (docs-state-name (ui-state-docs st4)) "pwd")
  (check-equal? (length (docs-state-entries (ui-state-docs st4))) 2)
  ;; focus docs and navigate history with [ / ]
  (define-values (st5 _c5 _e5) (ui-handle-key st4 c4 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st5) 'docs)
  (define-values (st6 _c6 _e6) (ui-handle-key st5 c4 'left ctrl-mods))
  (check-equal? (docs-state-name (ui-state-docs st6)) "echo")
  (define-values (st7 _c7 _e7) (ui-handle-key st6 c4 'right ctrl-mods))
  (check-equal? (docs-state-name (ui-state-docs st7)) "pwd")
  ;; lock current entry; follow-mode async result should not replace display
  (define-values (st8 _c8 _e8) (ui-handle-key st7 c4 #\l ctrl-mods))
  (check-true (docs-state-locked? (ui-state-docs st8)))
  (define st8b (ui-state-set-input-view-text st8 "ls"))
  (define st9 (ui-docs-query st8b c4 'follow))
  (define ds9 (ui-state-docs st9))
  (check-true (and (docs-state-request-id ds9) #t)) ; external ls lookup submitted
  (define id9 (docs-state-request-id ds9))
  (define st10
    (ui-docs-receive st9 (docs-result id9 'ok "ls" 'external 'shell
                                      '("ls" "── man 1 ──" "new") (hash))))
  (check-equal? (docs-state-name (ui-state-docs st10)) "pwd")
  (check-equal? (length (docs-state-entries (ui-state-docs st10))) 3))


;; ── state consistency / renderer regression ──────────────────────────

(test-case "wide Chinese doc lines render inside the window border"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 20 #:cols 50))
  (define st1 (type-text st0 ctx "ls"))
  (define-values (st2 _c2 _e2) (query-docs st1 ctx))
  (define id (docs-state-request-id (ui-state-docs st2)))
  (define lines
    '("ls"
      "── man 1 ──"
      "名称"
      "这是一个包含中文宽字符的文档行，用来测试边框是否会被覆盖。"
      "echo 结束"))
  (define st3 (ui-docs-receive
               st2
               (docs-result id 'ok "ls" 'external 'shell lines (hash))))
  (define scr (ui-render st3 ctx))
  ;; Every screen run fits inside the screen and adjacent runs never overlap
  ;; (the old char-indexed grid wrote wide chars into consecutive cells).
  (for ([r (in-range (screen-height scr))])
    (define row (sort (screen-row scr r) < #:key run-column))
    (let loop ([rs row])
      (when (pair? rs)
        (define cur (car rs))
        (define end (+ (run-column cur) (run-length cur)))
        (check-true (<= end (screen-width scr)))
        (when (pair? (cdr rs))
          (check-true (<= end (run-column (cadr rs)))))
        (loop (cdr rs)))))
  ;; Right border survives on every docs content row.
  (define layout (ui-state-layout st3))
  (define dr (bottom-layout-window-rect layout 'docs))
  (for ([r (in-range (add1 (rect-y dr)) (sub1 (rect-bottom dr)))])
    (check-true (string-suffix? (screen-row-text scr r) "│")))
  ;; Border-only top/bottom rows start/end with corners.
  (check-true (string-contains? (screen-row-text scr (rect-y dr)) "┌"))
  (check-true (string-contains? (screen-row-text scr (rect-y dr)) "┐"))
  (check-true (string-contains? (screen-row-text scr (sub1 (rect-bottom dr))) "└"))
  (check-true (string-contains? (screen-row-text scr (sub1 (rect-bottom dr))) "┘")))

(test-case "C-down/C-up focus cycle preserves input state and Enter submits"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 20 #:cols 60))
  (define st1 (type-text st0 ctx "ls"))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (define id (docs-state-request-id (ui-state-docs st2)))
  (define st3 (ui-docs-receive
               st2
               (docs-result id 'ok "ls" 'external 'shell
                            '("ls" "── man 1 ──" "NAME" "ls") (hash))))
  (define-values (st4 _c4 _e4) (press st3 ctx2 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st4) 'docs)
  (define-values (st5 _c5 _e5) (press st4 ctx2 'up ctrl-mods))
  (check-equal? (ui-state-focus-id st5) 'input)
  (check-equal? (input-view-text (ui-state-input st5)) "ls")
  ;; Clear input, type a command and submit; state must still be live.
  (define st6 (type-text (ui-state-set-input-view-text st5 "") ctx2 "echo hi"))
  (check-equal? (input-view-text (ui-state-input st6)) "echo hi")
  (check-equal? (ui-submit-plan st6) (list 'run-shell "echo hi"))
  (define-values (st7 _ctx7 _exit7) (ui-submit st6 ctx2))
  (check-equal? (input-view-text (ui-state-input st7)) "")
  (check-not-false (member (list 'run-source "echo hi") (log-items log))))

(test-case "opening docs closes transient completion; focus movement keeps it"
  ;; Case 1: completion is open when C-x d opens docs -> completion closes.
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 20 #:cols 60))
  (define st1-typed (type-text st0 ctx "ec"))
  (define-values (st1 _ct _et) (press st1-typed ctx 'tab no-mods))
  (check-true (ui-completion-open? st1))
  (define-values (st2 ctx2 _e2) (query-docs st1 ctx))
  (check-true (ui-docs-open? st2))
  (check-false (ui-completion-open? st2))
  (define-values (st3 _c3 _e3) (press st2 ctx2 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st3) 'docs)
  (define-values (st4 _c4 _e4) (press st3 ctx2 'up ctrl-mods))
  (check-equal? (ui-state-focus-id st4) 'input)
  ;; Enter submits the input instead of being stolen by stale completion.
  (define-values (st5 _c5 _e5) (press st4 ctx2 'enter no-mods))
  (check-equal? (input-view-text (ui-state-input st5)) "")
  (check-not-false (member (list 'run-source "ec") (log-items log)))

  ;; Case 2: docs already open, completion opens on input, then C-down focuses
  ;; docs -> the completion window stays visible; focus movement never closes
  ;; bottom windows.
  (define-values (st0b ctxb _logb)
    (make-test-ui default-display-profile #:rows 20 #:cols 60))
  (define st1b (type-text st0b ctxb "echo"))
  (define-values (st2b ctx2b _e2b) (query-docs st1b ctxb))
  (check-true (ui-docs-open? st2b))
  (define st3b-typed (type-text (ui-state-set-input-view-text st2b "") ctx2b "ec"))
  (define-values (st3b _ctb _etb) (press st3b-typed ctx2b 'tab no-mods))
  (check-true (ui-completion-open? st3b))
  (define-values (st4b ctx4b _e4b) (press st3b ctx2b 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st4b) 'docs)
  (check-true (ui-completion-open? st4b))
  (check-true (window-visible?
               (bottom-stack-ref (ui-state-stack st4b) 'completion)))
  ;; While docs is focused completion does not steal its keys (Tab would move
  ;; the completion selection if it still owned the key).
  (define idx-before (completion-state-index (ui-state-completion st4b)))
  (define-values (st4c _c4c _e4c) (press st4b ctx4b 'tab no-mods))
  (check-equal? (ui-state-focus-id st4c) 'docs)
  (check-equal? (completion-state-index (ui-state-completion st4c)) idx-before)
  ;; C-down keeps cycling through visible windows with completion still open.
  (define-values (st4d ctx4d _e4d) (press st4c ctx4b 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st4d) 'completion)
  (check-true (ui-completion-open? st4d))
  (define-values (st5b ctx5b _e5b) (press st3b ctx2b 'down ctrl-mods))
  (define-values (st5c ctx5c _e5c) (press st5b ctx5b 'up ctrl-mods))
  (check-equal? (ui-state-focus-id st5c) 'input)
  (check-true (ui-completion-open? st5c)))


(test-case "docs state transitions preserve session and input cursor state"
  (define-values (st0 ctx log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60))
  (define st1 (type-text st0 ctx "echo hi"))
  ;; move cursor left once, then open docs / receive / focus-cycle / close
  (define-values (st2 ctx2 _e2) (ui-handle-key st1 ctx 'left no-mods))
  (define sess0 (ui-context-session ctx2))
  (define cfg0 (session-config-env sess0))
  (define rt0 (session-runtime-env sess0))
  (define-values (st3 ctx3 _e3) (query-docs st2 ctx2))
  (define id (docs-state-request-id (ui-state-docs st3)))
  (define st4 (ui-docs-receive
               st3
               (docs-result id 'ok "echo" 'external 'shell
                            '("echo" "── man 1 ──" "ECHO") (hash))))
  (define-values (st5 _c5 _e5) (press st4 ctx3 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st5) 'docs)
  (define-values (st6 _c6 _e6) (press st5 ctx3 'up ctrl-mods))
  (check-equal? (ui-state-focus-id st6) 'input)
  (check-equal? (input-view-text (ui-state-input st6)) "echo hi")
  (define-values (st6f _c6f _e6f) (press st6 ctx3 'down ctrl-mods))
  (check-equal? (ui-state-focus-id st6f) 'docs)
  (define-values (st7 _c7 _e7) (press st6f ctx3 #\g ctrl-mods))
  (check-false (ui-docs-open? st7))
  (check-equal? (ui-state-focus-id st7) 'input)
  ;; Docs UI flow never mutates session config/runtime or input text.
  (check-equal? (session-config-env (ui-context-session ctx3)) cfg0)
  (check-equal? (session-runtime-env (ui-context-session ctx3)) rt0)
  (check-equal? (input-view-text (ui-state-input st7)) "echo hi")
  (check-equal? (ui-submit-plan st7) (list 'run-shell "echo hi")))


(test-case "man capture uses argv spawn without shell and cleans pages"
  (define old-man (getenv "MAGICSH_MAN"))
  (dynamic-wind
   (λ () (putenv "MAGICSH_MAN" "/bin/echo"))
   (λ ()
     (define page (man-page-result "ls" #:section 1))
     (check-not-false page)
     (check-true (string-contains? (man-page-content page) "1 ls")))
   (λ ()
     (putenv "MAGICSH_MAN" (or old-man ""))))
  (check-equal? (clean-man-text "ab\bX\r\n") "aX\n")
  (check-true (looks-like-missing? "No manual entry for foo"))
  ;; man capture is registered/reaped through the unified child manager.
  (check-equal?
   (for/list ([pid (in-list (child-manager-active-pids default-child-manager))]
              #:do [(define rec (child-manager-ref default-child-manager pid))]
              #:when (and rec (eq? (child-record-kind rec) 'capture)))
     pid)
   '()))


(test-case "helper process roundtrip and unified child manager cleanup"
  (install-signal-policy!)
  (define hp (start-helper-process (list "/bin/cat") #:meta 'test-cat))
  (check-true (helper-alive? hp))
  (define pid (helper-pid hp))
  (check-not-false (child-manager-ref default-child-manager pid))
  (helper-send! hp '(ping (list 1 "two")))
  (check-equal? (helper-read! hp) '(ping (list 1 "two")))
  (helper-terminate! hp #:grace-ms 200)
  (check-false (child-manager-ref default-child-manager pid))
  (check-equal? (shell-signal-mask-violations) '()))

(test-case "docs runtime uses a real helper process asynchronously"
  (define old-man (getenv "MAGICSH_MAN"))
  (dynamic-wind
   (λ () (putenv "MAGICSH_MAN" "/bin/echo"))
   (λ ()
     (install-signal-policy!)
     (define rt (make-docs-runtime))
     (define req
       (make-docs-request #:id 1 #:service 'man #:name "ls"
                          #:query-name "ls" #:target-kind 'external
                          #:source 'shell #:modules '()))
     (docs-runtime-submit! rt req)
     (check-not-false (sync/timeout 15 (docs-runtime-ready-evt rt)))
     (define results (docs-runtime-drain! rt))
     (check-equal? (length results) 1)
     (define res (car results))
     (check-equal? (docs-result-id res) 1)
     (check-equal? (docs-result-status res) 'ok)
     (check-true (string-contains?
                  (string-join (docs-result-lines res) "\n") "1 ls"))
     ;; stop must reap the helper process and not leave a registry entry.
     (define pids (child-manager-active-pids default-child-manager))
     (docs-runtime-stop! rt)
     (for ([pid (in-list pids)])
       (check-false (child-manager-ref default-child-manager pid)))
     (check-equal? (shell-signal-mask-violations) '()))
   (λ () (putenv "MAGICSH_MAN" (or old-man "")))))

(test-case "repl completion uses Racket syntax and docs follow local defs"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 20 #:cols 60))
  (define-values (st1 ctx1 _e1) (ui-handle-key st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st1)) 'repl)
  (define st2
    (ui-state-set-input-view-text
     st1 "(define (my-helper x) (+ x 1))\n(my-h"))
  (define st3 (ui-completion-refresh st2 ctx1))
  (define cs (ui-state-completion st3))
  (check-true (completion-state-open? cs))
  (check-not-false (member "my-helper" (completion-state-candidates cs)))
  ;; The typed prefix is always the first candidate so accepting it keeps the
  ;; input text unchanged.
  (check-equal? (car (completion-state-candidates cs)) "my-h")
  ;; docs query for the selected local definition completes synchronously
  (define st4 (ui-docs-query-name st3 ctx1 "my-helper"))
  (define ds (ui-state-docs st4))
  (check-equal? (docs-state-name ds) "my-helper")
  (check-false (docs-state-request-id ds))
  (check-true (string-contains?
               (string-join (docs-state-lines ds) "\n")
               "(define (my-helper x)")))

(test-case "custom command docs resolve from env command-spec meta and change with env"
  (define cfg0
    (config-env-bind-shell-command
     (config-env-define-sh default-config-env
                           '(greet (who string #:positional? #t))
                           '(sh-cmd "echo" who))
     "greet" 'greet))
  (define cfg1 (config-env-set-command-doc cfg0 "greet" "Say hello to WHO."))
  ;; Shell and repl lookups both see the doc attached to the command spec.
  (define t-shell (docs-target-at 'shell "greet bob" 2 cfg1 '()))
  (check-equal? (doc-target-kind t-shell) 'sh-def)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-shell) "\n")
               "Say hello to WHO."))
  (define t-repl (docs-target-at 'repl "(greet \"bob\")" 3 cfg1 '()))
  (check-equal? (doc-target-kind t-repl) 'sh-def)
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-repl) "\n")
               "Say hello to WHO."))
  ;; Switching back to an env without the doc removes it; docs are not global.
  (define t-old (docs-target-at 'shell "greet bob" 2 cfg0 '()))
  (check-false (string-contains?
                (string-join (doc-target-local-lines t-old) "\n")
                "Say hello to WHO."))
  ;; Structured docs render standard sections.
  (define cfg2
    (config-env-set-command-doc
     cfg0 "greet"
     (hash 'usage "greet WHO"
           'description "Custom structured docs."
           'examples '("greet world"))))
  (define lines (doc-target-local-lines
                 (docs-target-at 'shell "greet" 2 cfg2 '())))
  (define text (string-join lines "\n"))
  (check-true (string-contains? text section-usage))
  (check-true (string-contains? text "greet WHO"))
  (check-true (string-contains? text "Custom structured docs."))
  (check-true (string-contains? text section-examples))
  ;; External commands with custom docs complete locally instead of using man.
  (define cfg3
    (config-env-set-command-doc default-config-env "ls" "Project-local ls docs."))
  (define t-ls (docs-target-at 'shell "ls -l" 1 cfg3 '()))
  (check-equal? (doc-target-kind t-ls) 'external)
  (check-true (pair? (doc-target-local-lines t-ls)))
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-ls) "\n")
               "Project-local ls docs.")))
