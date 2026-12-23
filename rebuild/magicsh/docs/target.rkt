#lang racket

;;; rebuild/magicsh/docs/target.rkt - resolve cursor context to a doc target
;;;
;;; Pure: input is mode + line text + cursor char column + config-env, plus
;;; session required modules for Racket library docs.  No UI or IO dependency.
;;;
;;; Target kinds:
;;;   'builtin | 'sh-def | 'shell-function | 'alias | 'composition
;;;        -> local-lines is already complete; no async job needed
;;;   'external
;;;        -> async man(1) lookup
;;;   'sexp-builtin
;;;        -> local static docs for magicsh s-exp API
;;;   'racket-local
;;;        -> local Racket definition snippet from current input/session
;;;   'racket-library
;;;        -> async setup/xref + bluebox + HTML lookup

(require racket/list
         racket/path
         racket/string
         "../env/config.rkt"
         "../env/command-spec.rkt"
         "../racket/source.rkt"
         "../racket/analysis.rkt"
         "../racket/local-docs.rkt"
         "../racket/pool.rkt"
         "command-docs.rkt")

(provide
 (struct-out doc-target)
 docs-target-at
 docs-target-for-shell-name
 docs-target-for-sexp-name
 docs-target-query-name)

(struct doc-target
  (name          ; display name (word as typed, or command name)
   kind          ; symbol
   source        ; 'shell | 'sexp
   local-lines   ; #f | (listof string): synchronous complete doc
   meta)         ; hash: query-name, modules, etc.
  #:transparent)

(define (docs-target-query-name t)
  (hash-ref (doc-target-meta t) 'query-name (doc-target-name t)))

;; ── word / command extraction ─────────────────────────────────────────

(define shell-delimiters
  (list #\space #\tab #\newline #\return
        #\; #\| #\& #\< #\> #\( #\) #\{ #\}
        #\[ #\] #\' #\" #\`))

(define sexp-delimiters
  (list #\space #\tab #\newline #\return
        #\( #\) #\[ #\] #\{ #\}
        #\' #\" #\` #\, #\;))

(define shell-command-ops
  (list #\; #\| #\& #\< #\> #\( #\) #\{ #\}
        #\newline #\return))

(define (delimiter? delims ch)
  (and (memv ch delims) #t))

(define (word-at-col line col delims)
  (define n (min (max 0 col) (string-length line)))
  (define end
    (let loop ([i n])
      (cond
        [(>= i (string-length line)) i]
        [(delimiter? delims (string-ref line i)) i]
        [else (loop (add1 i))])))
  (define start
    (let loop ([i n])
      (cond
        [(zero? i) 0]
        [(delimiter? delims (string-ref line (sub1 i))) i]
        [else (loop (sub1 i))])))
  (and (< start end) (substring line start end)))

;; Find the segments of the line split on unquoted shell operators.
;; This is deliberately heuristic and handles incomplete input.
(define (shell-segments line)
  (define n (string-length line))
  (define (flush segs seg-start end)
    (if (= seg-start end)
        segs
        (cons (list seg-start end) segs)))
  (define-values (segs _seg-start _quote-ch)
    (let loop ([i 0] [seg-start 0] [quote-ch #f] [segs '()])
      (cond
        [(>= i n)
         (values (flush segs seg-start n) seg-start quote-ch)]
        [else
         (define ch (string-ref line i))
         (cond
           [quote-ch
            (cond
              [(and (char=? ch #\\) (< (add1 i) n))
               (loop (+ i 2) seg-start quote-ch segs)]
              [(char=? ch quote-ch)
               (loop (add1 i) seg-start #f segs)]
              [else
               (loop (add1 i) seg-start quote-ch segs)])]
           [(and (char=? ch #\\) (< (add1 i) n))
            (loop (+ i 2) seg-start quote-ch segs)]
           [(or (char=? ch #\') (char=? ch #\"))
            (loop (add1 i) seg-start ch segs)]
           [(delimiter? shell-command-ops ch)
            (loop (add1 i) (add1 i) #f (flush segs seg-start i))]
           [else
            (loop (add1 i) seg-start #f segs)])])))
  (reverse segs))

(define (segment-at line col)
  (define c (min (max 0 col) (string-length line)))
  (define segs (shell-segments line))
  (or (for/first ([s (in-list segs)]
                  #:when (and (<= (car s) c) (<= c (cadr s))))
        s)
      (and (pair? segs) (car segs))
      (list 0 (string-length line))))

(define (skip-ws s i)
  (let loop ([j i])
    (cond
      [(>= j (string-length s)) j]
      [(char-whitespace? (string-ref s j)) (loop (add1 j))]
      [else j])))

(define assignment-rx #px"^[A-Za-z_][A-Za-z0-9_]*=")

;; Extract the command word of the simple command at cursor.
(define (shell-command-word-at line col)
  (define seg (segment-at line col))
  (define text (substring line (car seg) (cadr seg)))
  (let loop ([i (skip-ws text 0)])
    (cond
      [(>= i (string-length text))
       ;; fall back to the word under cursor
       (word-at-col line col shell-delimiters)]
      [else
       (define rest (substring text i))
       (define end
         (let find ([j i])
           (cond
             [(>= j (string-length text)) j]
             [(delimiter? shell-delimiters (string-ref text j)) j]
             [else (find (add1 j))])))
       (define token (substring text i end))
       (cond
         [(regexp-match? assignment-rx token)
          (loop (skip-ws text end))]
         [(string=? token "")
          (loop (skip-ws text end))]
         [else token])])))

(define (sexp-identifier-at line col)
  (word-at-col line col sexp-delimiters))

;; ── target classification ─────────────────────────────────────────────

(define (path-basename name)
  (define v (with-handlers ([exn? (λ (_) #f)])
              (file-name-from-path name)))
  (if (and v (path? v))
      (path->string v)
      name))

(define (external-target name source)
  (define query (path-basename name))
  (doc-target name 'external source #f
              (hash 'query-name query)))

(define (local-target name kind source lines meta)
  (doc-target name kind source lines meta))

(define (docs-target-for-shell-name cfg name)
  (define spec (config-env-command-spec cfg name))
  (cond
    [(not spec)
     (external-target name 'shell)]
    [else
     (case (command-spec-kind spec)
       [(external)
        (define program (command-spec-payload spec))
        (define query (path-basename program))
        (doc-target name 'external 'shell #f
                    (hash 'query-name query
                          'program program))]
       [(alias)
        (local-target name 'alias 'shell
                      (alias-doc-lines spec)
                      (hash 'target (command-spec-payload spec)))]
       [else
        (define lines (command-spec-local-lines spec))
        (local-target name (command-spec-kind spec) 'shell lines
                      (hash 'spec-kind (command-spec-kind spec)))])]))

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

(define (docs-target-for-sexp-name cfg name modules
                                   #:text [text #f]
                                   #:session-defs [session-defs (hash)]
                                   #:specs [specs '()]
                                   #:base-dir [base-dir (current-directory)]
                                   #:cache [cache #f])
  (define sym (with-handlers ([exn? (λ (_) #f)])
                (string->symbol name)))
  (define spec (and sym (config-env-def cfg sym)))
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
    [spec
     (define lines (command-spec-local-lines spec))
     (if lines
         (local-target name (command-spec-kind spec) 'sexp lines
                       (hash 'def sym))
         (doc-target name 'racket-library 'sexp #f
                     (hash 'modules (list 'racket/base 'racket))))]
    [(hash-ref defs name #f)
     => (λ (snippet)
          (define lines
            (append (list name "── 本地定义 ──")
                    (string-split snippet "\n" #:trim? #f)))
          (local-target name 'racket-local 'sexp lines
                        (hash 'local-name name)))]
    [(sexp-builtin-doc-lines name)
     => (λ (lines)
          (local-target name 'sexp-builtin 'sexp lines (hash)))]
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
     (doc-target name 'racket-library 'sexp #f
                 (hash 'query-name query-name
                       'modules mods
                       'binding binding))]))

(define (docs-target-at mode line col cfg modules
                        #:text [text #f]
                        #:session-defs [session-defs (hash)]
                        #:specs [specs '()]
                        #:base-dir [base-dir (current-directory)]
                        #:cache [cache #f])
  (unless (memq mode '(shell sexp))
    (error 'docs-target-at "expected shell or sexp mode, got: ~s" mode))
  (define word
    (if (eq? mode 'shell)
        (shell-command-word-at line col)
        (sexp-identifier-at line col)))
  (cond
    [(or (not word) (string=? word "")) #f]
    [(eq? mode 'shell) (docs-target-for-shell-name cfg word)]
    [else (docs-target-for-sexp-name cfg word modules
                                     #:text text
                                     #:session-defs session-defs
                                     #:specs specs
                                     #:base-dir base-dir
                                     #:cache cache)]))
