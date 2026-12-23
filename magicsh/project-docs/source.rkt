#lang racket

;;; magicsh/project-docs/source.rkt - lookup source for project documentation
;;;
;;; Resolves names defined by magicsh itself (shell command-specs, aliases,
;;; sh-defs, shell functions, compositions, static repl/project API entries and
;;; project topic pages).  This module never loads or inspects Racket source
;;; text, Racket namespaces, xref/bluebox docs or man(1); those remain in the
;;; separate Racket docs source and docs helper service.

(require racket/list
         racket/path
         racket/pretty
         racket/string
         "../env/config.rkt"
         "../env/command-spec.rkt"
         "../env/arg-spec.rkt"
         "../syntax/display.rkt"
         "../docs/text.rkt"
         "catalog.rkt")

(provide
 (struct-out project-doc-source)
 project-doc-source-for-command-spec
 project-doc-source-for-shell-name
 project-doc-source-for-repl-name
 builtin-doc-lines
 sh-def-doc-lines
 shell-function-doc-lines
 alias-doc-lines
 composition-doc-lines
 command-spec-local-lines
 repl-builtin-doc-lines
 project-topic-doc-lines
 project-api-names
 project-topic-names)

;; name  : display name
;; kind  : 'builtin | 'sh-def | 'shell-function | 'alias | 'composition
;;         | 'external | 'repl-builtin | 'project-topic
;; lines : complete local doc lines, or #f for 'external (man lookup)
;; meta  : hash with query-name/program/def/spec-kind/etc.
(struct project-doc-source (name kind lines meta) #:transparent)

;; ── command-spec local docs ───────────────────────────────────────────

(define (pretty-lines form)
  (string-split (string-trim (pretty-format form)) "\n" #:trim? #f))

(define (sh-def-doc-lines src)
  (define name (sh-def-source-name src))
  (define params (sh-def-source-params src))
  (define body (sh-def-source-body src))
  (define sig
    (format "(define-sh (~a~a)"
            name
            (apply string-append
                   (for/list ([p (in-list params)])
                     (format " ~a" (param-decl-display p))))))
  (append
   (list (symbol->string name)
         section-type
         "sh-def (repl command definition)"
         section-signature
         (string-append sig ")"))
   (if (null? body)
       '()
       (cons section-definition
             (append* (for/list ([f (in-list body)])
                        (pretty-lines f)))))))

(define (shell-function-doc-lines spec)
  (define body (shell-function-source-body (command-spec-payload spec)))
  (append
   (list (format "~a" (command-spec-name spec))
         section-type
         "shell function (shell syntax function)"
         section-definition)
   (string-split (stage-command->display body) "\n" #:trim? #f)))

(define (alias-doc-lines spec)
  (define target (command-spec-payload spec))
  (list (format "~a" (command-spec-name spec))
        section-type
        "alias"
        section-target
        (format "~s" target)))

(define (composition-doc-lines spec)
  (list (format "~a" (command-spec-name spec))
        section-type
        "composition"
        section-composition
        (format "~s" (command-spec-payload spec))))

(define (command-spec-local-lines spec)
  (and (command-spec? spec)
       (case (command-spec-kind spec)
         [(builtin) (builtin-doc-lines (command-spec-payload spec))]
         [(sh-def) (sh-def-doc-lines (command-spec-payload spec))]
         [(shell-function) (shell-function-doc-lines spec)]
         [(alias) (alias-doc-lines spec)]
         [(composition) (composition-doc-lines spec)]
         [else #f])))

(define (project-doc-source-for-command-spec name spec)
  (define lines (command-spec-local-lines spec))
  (and lines
       (project-doc-source
        name
        (command-spec-kind spec)
        lines
        (hash 'spec-kind (command-spec-kind spec)))))

;; ── shell lookup ──────────────────────────────────────────────────────

(define (path-basename name)
  (define v (with-handlers ([exn? (λ (_) #f)])
              (file-name-from-path name)))
  (if (and v (path? v))
      (path->string v)
      name))

(define (topic-source name)
  (define lines (project-topic-doc-lines name))
  (and lines
       (project-doc-source name 'project-topic lines
                           (hash 'project-topic name))))

;; -> project-doc-source | #f
;;
;; For a bound external command, returns kind 'external with #f lines and
;; query-name/program meta so docs/target.rkt can submit a man lookup for the
;; program basename.  Unbound names fall back to project topic lookup and then
;; #f (caller treats them as external man candidates).
(define (project-doc-source-for-shell-name cfg name)
  (define spec (config-env-command-spec cfg name))
  (cond
    [(not spec) (topic-source name)]
    [else
     (case (command-spec-kind spec)
       [(external)
        (define program (command-spec-payload spec))
        (project-doc-source name 'external #f
                            (hash 'query-name (path-basename program)
                                  'program program))]
       [else
        (project-doc-source name
                            (command-spec-kind spec)
                            (command-spec-local-lines spec)
                            (hash 'spec-kind (command-spec-kind spec)))])]))

;; ── repl lookup ───────────────────────────────────────────────────────

(define (normalize-name name)
  (cond
    [(string? name) name]
    [(symbol? name) (symbol->string name)]
    [else (format "~a" name)]))

;; -> project-doc-source | #f
;;
;; Handles project definitions/API/topic names only.  Any other identifier
;; belongs to the separate Racket documentation source (local defs / xref).
(define (project-doc-source-for-repl-name cfg name)
  (define norm (normalize-name name))
  (define sym (with-handlers ([exn? (λ (_) #f)])
                (string->symbol norm)))
  (define spec (and sym (config-env-def cfg sym)))
  (cond
    [(and spec (not (eq? (command-spec-kind spec) 'external)))
     (define lines (command-spec-local-lines spec))
     (and lines
          (project-doc-source norm
                              (command-spec-kind spec)
                              lines
                              (hash 'def sym
                                    'spec-kind (command-spec-kind spec))))]
    [(repl-builtin-doc-lines norm)
     => (λ (lines)
          (project-doc-source norm 'repl-builtin lines
                              (hash 'project-api norm)))]
    [(topic-source norm)
     => (λ (src)
          (project-doc-source norm
                              (project-doc-source-kind src)
                              (project-doc-source-lines src)
                              (project-doc-source-meta src)))]
    [else #f]))
