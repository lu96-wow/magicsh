#lang racket

;;; Tests for the functional completion core and shell/sexp providers.
;;; Covers provider algebra, context classification, command/alias/PATH/
;;; variable/file providers, quoting, and UI replace-range acceptance.

(require rackunit
         racket/file
         racket/list
         racket/string
         (prefix-in tui: tui)
         "../magicsh/completion/core.rkt"
         "../magicsh/completion/context.rkt"
         "../magicsh/completion/shell.rkt"
         "../magicsh/completion/sexp.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/posix/alias.rkt"
         "../magicsh/session.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "ui-helpers.rkt")

(define no-mods (tui:mods #f #f #f))
(define ctrl-mods (tui:mods #t #f #f))

(define (type-text st ctx text)
  (for/fold ([s st]) ([ch (in-string text)])
    (define-values (s* _c _e) (ui-handle-key s ctx ch no-mods))
    s*))

(define (request-for session mode line col)
  (input-completion-request mode line 0 col line session))

(define (result-candidates result)
  (completion-result-candidates result))

(define (result-texts result)
  (map candidate-text (result-candidates result)))

(define (find-candidate result text)
  (for/first ([c (in-list (result-candidates result))]
              #:when (string=? (candidate-text c) text))
    c))

(define (make-executable-file path)
  (call-with-output-file path
    (λ (out) (display "#!/bin/sh\n" out))
    #:exists 'truncate)
  (file-or-directory-permissions path #o755))

;; ── core algebra ──────────────────────────────────────────────────────

(test-case "completion provider algebra is pure and composable"
  (define req
    (completion-request 'shell "a" 0 1 "a" 0 1 (hash) #f))

  (define base
    (from-list-provider
     (list (candidate "alpha" #:kind 'file #:priority 5)
           (candidate "apricot" #:kind 'file #:priority 1)
           (candidate "banana" #:kind 'file #:priority 0))))
  (define r1 (run-completion req base))
  (check-equal? (result-texts r1) '("a" "apricot" "alpha"))
  (check-equal? (completion-candidate-kind (car (result-candidates r1))) 'prefix)

  (define limited (run-completion req base #:limit 2))
  (check-equal? (result-texts limited) '("a" "apricot"))

  ;; prefix filter removes non-matching candidates
  (check-equal? (result-texts
                 (run-completion req (from-list-provider '("banana"))))
                '())

  ;; map/filter/merge/dedupe choose the lower-priority duplicate
  (define p1
    (map-provider
     (λ (_req c) (candidate-map c #:description "low"))
     (from-list-provider (list (candidate "alpha" #:priority 2)))))
  (define p2
    (map-provider
     (λ (_req c) (candidate-map c #:description "high"))
     (from-list-provider (list (candidate "alpha" #:priority 0)
                               (candidate "apricot" #:priority 0)))))
  (define merged (run-completion req (merge-provider p1 p2)))
  (check-equal? (result-texts merged) '("a" "alpha" "apricot"))
  (check-equal? (completion-candidate-description
                 (find-candidate merged "alpha"))
                "high")

  ;; filter-provider / guard-provider / fallback-provider / dispatch-provider
  (define only-file
    (filter-provider (λ (_req c) (eq? (completion-candidate-kind c) 'file))
                     base))
  (check-equal? (length (result-candidates (run-completion req only-file))) 3)

  (define guarded
    (guard-provider (λ (r) (string=? (completion-request-prefix r) "a")) base))
  (check-equal? (length (result-candidates (run-completion req guarded))) 3)
  (define blocked
    (guard-provider (λ (r) (string=? (completion-request-prefix r) "z")) base))
  (check-equal? (result-candidates (run-completion req blocked)) '())

  (define fb
    (fallback-provider
     (from-list-provider '())
     (from-list-provider (list (candidate "apricot")))))
  (check-equal? (result-texts (run-completion req fb)) '("a" "apricot"))

  (define dispatched
    (dispatch-provider
     (λ (r) (completion-request-mode r))
     `((shell . ,base))
     #:else (from-list-provider '())))
  (check-equal? (length (result-candidates (run-completion req dispatched))) 3))

;; ── context classification ────────────────────────────────────────────

(test-case "completion context classifies command/argument/variable/redir/assignment"
  (define session (make-test-session))
  (define (kind-of line)
    (define col (string-length line))
    (define req (input-completion-request 'shell line 0 col line session))
    (completion-context-kind (completion-request-context req)))

  (check-equal? (kind-of "ec") 'command)
  (check-equal? (kind-of "echo ec") 'argument)
  (check-equal? (kind-of "echo | ec") 'command)
  (check-equal? (kind-of "FOO=bar ec") 'command)
  (check-equal? (kind-of "echo $PA") 'variable)
  (check-equal? (kind-of "echo ${PA") 'variable)
  (check-equal? (kind-of "cat > al") 'redirect-target)
  (check-equal? (kind-of "FOO=al") 'assignment-value)

  (define req (input-completion-request 'shell "echo ${PA" 0 9
                                        "echo ${PA" session))
  (check-equal? (completion-request-prefix req) "${PA")
  (check-equal? (completion-request-replace-start req) 5))

;; ── shell command provider ────────────────────────────────────────────

(test-case "shell command completion merges bindings, aliases, keywords, PATH"
  (define tmp (path->string (make-temporary-file "magicsh-comp-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (define bindir (build-path tmp "bin"))
      (make-directory bindir)
      (make-executable-file (build-path bindir "e-tool"))
      (define session0
        (make-test-session #:cwd tmp
                           #:env (hash "PATH" (path->string bindir)
                                       "HOME" tmp)))
      (define rt (runtime-env-with-alias (session-runtime-env session0)
                                         "ealias" "echo aliased"))
      (define sess
        (struct-copy session session0 [runtime-env rt]))
      (define req (request-for sess 'shell "e" 1))
      (define result (run-completion req shell-completion-provider))

      (check-not-false (find-candidate result "echo"))
      (check-equal? (completion-candidate-kind
                     (find-candidate result "echo"))
                    'builtin)
      (check-equal? (completion-candidate-kind
                     (find-candidate result "e-tool"))
                    'external)
      (check-equal? (completion-candidate-kind
                     (find-candidate result "ealias"))
                    'alias)
      (check-equal? (completion-candidate-kind
                     (find-candidate result "elif"))
                    'keyword)
      ;; Builtins sort before keywords and PATH executables.
      (define texts (result-texts result))
      (check-true (< (index-of texts "echo") (index-of texts "elif")))
      (check-true (< (index-of texts "elif") (index-of texts "e-tool"))))
    (λ () (delete-directory/files tmp))))

;; ── shell variable + file providers ───────────────────────────────────

(test-case "shell variable completion covers config/inherited/braced variables"
  (define cfg0 (config-env-set-var default-config-env "MAGIC_CFG" "1"))
  (define session
    (make-test-session #:cfg cfg0
                       #:cwd "/work"
                       #:env (hash "PATH" "/bin" "HOME" "/work"
                                   "MAGIC_ENV" "2")))
  (define req1 (request-for session 'shell "echo $MA" 8))
  (define texts1 (result-texts (run-completion req1 shell-completion-provider)))
  (check-not-false (member "$MAGIC_CFG" texts1))
  (check-not-false (member "$MAGIC_ENV" texts1))

  (define req2 (request-for session 'shell "echo ${MA" 9))
  (define r2 (run-completion req2 shell-completion-provider))
  (check-not-false (member "${MAGIC_CFG}" (result-texts r2)))
  (check-not-false (member "${MAGIC_ENV}" (result-texts r2))))

(test-case "shell file completion handles dirs, hidden files, quoting and paths"
  (define tmp (path->string (make-temporary-file "magicsh-files-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (call-with-output-file (build-path tmp "alpha.txt")
        (λ (out) (display "a" out)))
      (call-with-output-file (build-path tmp "my file.txt")
        (λ (out) (display "m" out)))
      (call-with-output-file (build-path tmp ".hidden")
        (λ (out) (display "h" out)))
      (make-directory (build-path tmp "adir"))
      (define session
        (make-test-session #:cwd tmp #:env (hash "HOME" tmp)))

      (define req (request-for session 'shell "cat a" 5))
      (define r (run-completion req shell-completion-provider))
      (define texts (result-texts r))
      (check-not-false (member "alpha.txt" texts))
      (check-not-false (member "adir/" texts))
      (check-false (member ".hidden" texts))

      ;; hidden files appear when the prefix explicitly starts with '.'
      (define rh (run-completion (request-for session 'shell "cat ." 5)
                                 shell-completion-provider))
      (check-not-false (member ".hidden" (result-texts rh)))

      ;; spaces are shell-quoted on insert but shown raw in the menu
      (define rsp (run-completion (request-for session 'shell "cat my" 6)
                                  shell-completion-provider))
      (define csp (find-candidate rsp "my file.txt"))
      (check-not-false csp)
      (check-equal? (candidate-display-text csp) "my file.txt")
      (check-true (string-contains? (candidate-insert-text csp) "my file.txt"))
      (check-true (string-prefix? (candidate-insert-text csp) "'"))

      ;; subdirectory paths preserve the typed directory prefix
      (define rsub (run-completion (request-for session 'shell "cat ad" 6)
                                   shell-completion-provider))
      (check-not-false (member "adir/" (result-texts rsub)))

      ;; redirection target uses the same file provider
      (define rred (run-completion (request-for session 'shell "cat > al" 8)
                                   shell-completion-provider))
      (check-not-false (member "alpha.txt" (result-texts rred))))
    (λ () (delete-directory/files tmp))))

;; ── UI integration: range replacement + quoted insert ─────────────────

(test-case "shell completion UI replaces prefix and inserts quoted file name"
  (define tmp (path->string (make-temporary-file "magicsh-compui-~a" 'directory)))
  (dynamic-wind
    void
    (λ ()
      (call-with-output-file (build-path tmp "my file.txt")
        (λ (out) (display "m" out)))
      (define-values (st0 ctx _log)
        (make-test-ui default-display-profile
                      #:rows 12 #:cols 60
                      #:cwd tmp))
      (define st-typed (type-text st0 ctx "cat my"))
      ;; Shell completion does not auto-open while typing.
      (check-false (ui-completion-open? st-typed))
      (define-values (st1 _ct _et)
        (ui-handle-key st-typed ctx 'tab no-mods))
      (check-true (ui-completion-open? st1))
      (check-equal? (completion-state-candidates (ui-state-completion st1))
                    '("my" "my file.txt"))
      ;; First candidate is the typed prefix itself: Enter keeps input as-is
      ;; instead of silently replacing it with a suggestion.
      (define-values (stp _cp _ep)
        (ui-handle-key st1 ctx 'enter no-mods))
      (check-equal? (input-view-text (ui-state-input stp)) "cat my")
      (check-false (ui-completion-open? stp))
      ;; Moving to the real candidate replaces the prefix with quoted insert.
      (define-values (st2 _c2 _e2)
        (ui-handle-key st1 ctx 'down no-mods))
      (define-values (st3 _c3 _e3)
        (ui-handle-key st2 ctx 'enter no-mods))
      (check-equal? (input-view-text (ui-state-input st3)) "cat 'my file.txt'"))
    (λ () (delete-directory/files tmp))))


;; ── trigger policy: shell Tab-only, s-exp debounced auto ──────────────

(test-case "shell completion opens only on Tab and typing closes an open menu"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 12 #:cols 60))
  (define st1 (type-text st0 ctx "e"))
  (check-false (ui-completion-open? st1))
  (check-false (ui-completion-auto-pending st1))

  (define-values (st2 _c2 _e2)
    (ui-handle-key st1 ctx 'tab no-mods))
  (check-true (ui-completion-open? st2))

  ;; Typing another character closes the shell menu; it does not re-open or
  ;; schedule a delayed popup.
  (define-values (st3 _c3 _e3)
    (ui-handle-key st2 ctx #\c no-mods))
  (check-equal? (input-view-text (ui-state-input st3)) "ec")
  (check-false (ui-completion-open? st3))
  (check-false (ui-completion-auto-pending st3)))

(test-case "s-exp completion is debounced and ignores stale timer tokens"
  (define-values (st0 ctx _log)
    (make-test-ui default-display-profile #:rows 18 #:cols 60))
  (define-values (st1 _c1 _e1)
    (ui-handle-key st0 ctx #\t ctrl-mods))
  (check-equal? (input-view-mode (ui-state-input st1)) 'sexp)

  (define st2 (type-text st1 ctx "str"))
  (check-false (ui-completion-open? st2))
  (define pending1 (ui-completion-auto-pending st2))
  (check-true (completion-pending? pending1))
  (check-equal? (completion-pending-delay-ms pending1)
                sexp-completion-delay-ms)

  ;; Continue typing: the old token becomes stale and a new pending snapshot
  ;; is installed; firing the old timer must do nothing.
  (define st3 (type-text st2 ctx "ing-a"))
  (define pending2 (ui-completion-auto-pending st3))
  (check-true (completion-pending? pending2))
  (check-false (equal? (completion-pending-token pending1)
                       (completion-pending-token pending2)))
  (define st3-stale (fire-completion-timer st3 ctx
                                           (completion-pending-token pending1)))
  (check-false (ui-completion-open? st3-stale))
  (check-true (completion-pending? (ui-completion-auto-pending st3-stale)))

  ;; Firing the current timer opens completion with the typed prefix first.
  (define st4 (fire-completion-timer st3 ctx))
  (check-true (ui-completion-open? st4))
  (check-false (ui-completion-auto-pending st4))
  (define cands (completion-state-candidates (ui-state-completion st4)))
  (check-equal? (car cands) "string-a")
  (check-not-false (member "string-append" cands))

  ;; Explicit refresh cancels any pending timer and opens immediately.
  (define st5-typed (type-text (ui-state-set-input-view-text st4 "") ctx "str"))
  (check-true (completion-pending? (ui-completion-auto-pending st5-typed)))
  (define st6 (ui-completion-refresh st5-typed ctx))
  (check-true (ui-completion-open? st6))
  (check-false (ui-completion-auto-pending st6)))
