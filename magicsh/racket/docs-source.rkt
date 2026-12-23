#lang racket

;;; magicsh/racket/docs-source.rkt - Racket-side documentation lookup source
;;;
;;; Resolves a repl identifier against Racket local definitions (current input
;;; or session-recorded snippets) and Racket library documentation metadata
;;; (require specs, prefix/rename binding resolution, candidate modules).
;;; Project-defined docs (builtins/sh-def/project API/topics) are handled
;;; separately by project-docs/source.rkt.

(require racket/list
         racket/string
         "source.rkt"
         "analysis.rkt"
         "local-docs.rkt"
         "pool.rkt"
         "../docs/text.rkt")

(provide
 (struct-out racket-doc-source)
 racket-doc-source-for-repl-name)

;; name  : display name
;; kind  : 'racket-local | 'racket-library
;; lines : complete local lines for racket-local, #f for racket-library
;; meta  : hash with query-name/modules/binding/local-name
(struct racket-doc-source (name kind lines meta) #:transparent)

(define (normalize-def-key k)
  (if (string? k) k (format "~a" k)))

(define (local-defs-from-analysis text src)
  (if (not (and text src))
      (hash)
      (let ([raw
             (with-handlers ([exn? (λ (_) (hash))])
               (define entries (module-analysis-entries src))
               (if entries
                   (local-defs-of-entries text entries)
                   (local-defs-of-forms (module-analysis-forms src))))])
        (for/hash ([(k v) (in-hash raw)])
          (values (normalize-def-key k) v)))))

;; Merge session-recorded definition snippets with definitions in the current
;; input text (current text wins for the same name).  `src` is the already
;; parsed analysis for `text` so the source is not parsed twice per query.
(define (merged-local-defs text src session-defs)
  (define base
    (if (hash? session-defs)
        (for/hash ([(k v) (in-hash session-defs)])
          (values (normalize-def-key k) v))
        (hash)))
  (define from-text (local-defs-from-analysis text src))
  (for/fold ([h base]) ([(k v) (in-hash from-text)])
    (hash-set h k v)))

(define (safe-binding-module m)
  (cond
    [(symbol? m) m]
    [(path? m) (list 'file (path->string m))]
    [(string? m) (list 'file m)]
    [else m]))

(define (racket-doc-source-for-repl-name name modules
                                         #:text [text #f]
                                         #:session-defs [session-defs (hash)]
                                         #:specs [specs '()]
                                         #:base-dir [base-dir (current-directory)]
                                         #:cache [cache #f])
  (define src
    (if (and text (not (string=? text "")))
        (with-handlers ([exn:fail? (λ (_) #f)])
          (analyze-source #f text))
        #f))
  (define defs (merged-local-defs text src session-defs))
  (define text-specs (if src (module-analysis-specs src) '()))
  (define text-requires (if src (module-analysis-requires src) '()))
  (define all-specs (remove-duplicates (append text-specs specs) equal?))
  (define binding
    (and (pair? all-specs)
         (with-handlers ([exn:fail? (λ (_) #f)])
           (spec-binding-of name all-specs base-dir #f cache))))
  (cond
    [(hash-ref defs name #f)
     => (λ (snippet)
          (define lines
            (append (list name section-local-definition)
                    (string-split snippet "\n" #:trim? #f)))
          (racket-doc-source name 'racket-local lines
                             (hash 'local-name name)))]
    [else
     (define query-name (if binding (cadr binding) name))
     (define binding-module (and binding (safe-binding-module (car binding))))
     (define mods
       (remove-duplicates
        (append (if binding-module (list binding-module) '())
                text-requires
                (filter (λ (m) (or (symbol? m) (pair? m))) modules)
                (list 'racket/base 'racket))
        equal?))
     (racket-doc-source name 'racket-library #f
                        (hash 'query-name query-name
                              'modules mods
                              'binding binding))]))
