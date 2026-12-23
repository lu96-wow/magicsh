#lang racket

;;; Tests for Racket s-exp syntax completion and docs target integration.

(require rackunit
         racket/file
         racket/path
         racket/string
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/sexp/evaluator.rkt"
         "../magicsh/racket/completion.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/docs/target.rkt")

(define (members? xs ys) (andmap (λ (y) (and (member y xs) #t)) ys))
(define (has-sub? xs sub) (for/or ([x (in-list xs)]) (string-contains? x sub)))

(test-case "namespace symbols seed racket completion and hide internals"
  (define ns (make-base-namespace))
  (define seed (racket-namespace-completion-names ns))
  (define cands
    (racket-completion-candidates "" 0 0
                                  #:prefix "string-app"
                                  #:seed seed))
  (check-not-false (member "string-append" cands))
  (check-false (for/or ([c (in-list cands)]) (string-prefix? c "#%")))
  ;; static magicsh s-exp API names are available even before evaluation
  (define api
    (racket-completion-candidates "" 0 0
                                  #:prefix "sh-p"
                                  #:seed '()))
  (check-not-false (member "sh-pipe" api)))

(test-case "local definitions, bindings and symbols complete in current input"
  (define seed (racket-namespace-completion-names (make-base-namespace)))
  (define text "(define (my-helper x) (let ([inner 1]) (+ x inner)))\n(my-h")
  (define cands
    (racket-completion-candidates text 1 5 #:prefix "my-h" #:seed seed))
  (check-equal? cands '("my-helper"))
  (define bind-cands
    (racket-completion-candidates "(let ([inner 1]) inn)" 0 21
                                  #:prefix "inn" #:seed '()))
  (check-not-false (member "inner" bind-cands))
  ;; define-sh parameters/target are visible in s-exp mode too
  (define sh-cands
    (racket-completion-candidates
     "(define-sh (greet who) (sh-cmd \"echo\" who))\n(gree" 1 5
     #:prefix "gree" #:seed '()))
  (check-not-false (member "greet" sh-cands)))

(test-case "current require forms contribute exported names with wrappers"
  (define seed (racket-namespace-completion-names (make-base-namespace)))
  (define plain
    (racket-completion-candidates
     "(require racket/string)\n(string-jo" 1 9
     #:prefix "string-jo" #:seed seed))
  (check-not-false (member "string-join" plain))
  (define prefixed
    (racket-completion-candidates
     "(require (prefix-in s: racket/string))\ns:string-jo" 1 10
     #:prefix "s:string-jo" #:seed seed))
  (check-not-false (member "s:string-join" prefixed))
  (define only
    (racket-completion-candidates
     "(require (only-in racket/string string-join))\nstring-j" 1 8
     #:prefix "string-j" #:seed seed))
  (check-not-false (member "string-join" only))
  (define renamed
    (racket-completion-candidates
     "(require (rename-in racket/string [string-join join-strings]))\njoin-st" 1 7
     #:prefix "join-st" #:seed seed))
  (check-not-false (member "join-strings" renamed)))

(test-case "require and #lang module path completion"
  (define seed (racket-namespace-completion-names (make-base-namespace)))
  (define mod-cands
    (racket-completion-candidates "(require racket/str" 0 18
                                  #:prefix "racket/str" #:seed seed))
  (check-not-false (member "racket/string" mod-cands))
  (define lang-cands
    (racket-completion-candidates "#lang racket/str" 0 16
                                  #:prefix "racket/str" #:seed seed))
  (check-not-false (member "racket/string" lang-cands))
  ;; string require context completes local module files in base-dir
  (define dir (make-temporary-file "magicsh-comp-~a" 'directory))
  (dynamic-wind
    void
    (λ ()
      (call-with-output-file (build-path dir "localmod.rkt")
        #:exists 'replace
        (λ (out) (displayln "#lang racket" out)))
      (define local-cands
        (racket-completion-candidates "(require \"localm" 0 16
                                      #:prefix "localm"
                                      #:base-dir dir
                                      #:seed seed))
      (check-not-false (member "localmod" local-cands)))
    (λ () (with-handlers ([exn? void]) (delete-directory/files dir)))))

(test-case "evaluator records local defs and raw require specs for docs"
  (define cfg default-config-env)
  (define rt (initial-runtime-env #:cwd "/tmp" #:env (hash)))
  (define rctx (make-racket-context))
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (eval-sexp-source
   cfg rt rctx
   "(define (twice x) (* 2 x))\n(require (prefix-in s: racket/string))"
   #:io io)
  (define defs (racket-context-local-defs rctx))
  (check-true (hash-has-key? defs "twice"))
  (check-true (string-contains? (hash-ref defs "twice") "define (twice x)"))
  (check-not-false
   (member '(prefix-in s: racket/string)
           (racket-context-require-specs rctx))))

(test-case "sexp docs resolve local Racket defs and prefixed require bindings"
  (define text
    (string-append
     "(define (double x) (* 2 x))\n"
     "(require (prefix-in s: racket/string))\n"
     "(double 2)"))
  ;; local definition from current input completes synchronously
  (define t-local
    (docs-target-at 'sexp "(double 2)" 2 default-config-env '()
                    #:text text))
  (check-equal? (doc-target-name t-local) "double")
  (check-equal? (doc-target-kind t-local) 'racket-local)
  (check-true (pair? (doc-target-local-lines t-local)))
  (check-true (string-contains?
               (string-join (doc-target-local-lines t-local) "\n")
               "(define (double x)"))
  ;; session-recorded definition also works outside the current text
  (define t-session
    (docs-target-at 'sexp "(double 2)" 2 default-config-env '()
                    #:text "(double 2)"
                    #:session-defs (hash "double" "(define (double x) (* 2 x))")))
  (check-equal? (doc-target-kind t-session) 'racket-local)
  ;; prefix-in binding resolves the original identifier and module
  (define t-prefix
    (docs-target-at 'sexp "(s:string-join a b)" 4 default-config-env '()
                    #:text text))
  (check-equal? (doc-target-name t-prefix) "s:string-join")
  (check-equal? (docs-target-query-name t-prefix) "string-join")
  (check-equal? (doc-target-kind t-prefix) 'racket-library)
  (define mods (hash-ref (doc-target-meta t-prefix) 'modules '()))
  (check-not-false (member 'racket/string mods))
  (check-not-false (member 'racket/base mods)))
