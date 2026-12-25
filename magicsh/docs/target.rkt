#lang racket

;;; magicsh/docs/target.rkt - cursor context -> doc target dispatcher
;;;
;;; Pure: input is mode + line text + cursor char column + config-env, plus
;;; session required modules for Racket library docs.  This module only
;;; extracts the cursor word and dispatches between independent lookup sources:
;;;
;;;   * project docs (magicsh/project-docs/source.rkt):
;;;       builtins, sh-def, shell functions, aliases, compositions,
;;;       magicsh repl API, and project topic pages (local/synchronous)
;;;   * Racket docs (magicsh/racket/docs-source.rkt):
;;;       local Racket definitions and Racket library docs
;;;   * man(1) external command docs (async helper lookup)
;;;
;;; Target kinds:
;;;   'builtin | 'sh-def | 'shell-function | 'alias | 'composition
;;;       -> local-lines is already complete; no async job needed
;;;   'repl-builtin | 'project-topic
;;;       -> project docs static catalog (local, synchronous)
;;;   'external
;;;       -> async man(1) lookup
;;;   'racket-local
;;;       -> local Racket definition snippet from current input/session
;;;   'racket-library
;;;       -> async setup/xref + bluebox + HTML lookup

(require racket/list
         racket/path
         racket/string
         "../env/config.rkt"
         "../project-docs/source.rkt"
         "../racket/docs-source.rkt")

(provide
 (struct-out doc-target)
 docs-target-at
 docs-target-for-shell-name
 docs-target-for-repl-name
 docs-target-query-name)

(struct doc-target
  (name          ; display name (word as typed, or command name)
   kind          ; symbol
   source        ; 'shell | 'repl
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

(define repl-delimiters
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

(define (repl-identifier-at line col)
  (word-at-col line col repl-delimiters))

;; ── source dispatch ───────────────────────────────────────────────────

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

(define (docs-target-for-shell-name cfg name)
  (define src (project-doc-source-for-shell-name cfg name))
  (cond
    [(not src)
     (external-target name 'shell)]
    [(eq? (project-doc-source-kind src) 'external)
     ;; External commands normally use async man(1) lookup (local-lines #f),
     ;; but an env-provided custom doc makes them complete locally.
     (doc-target (project-doc-source-name src)
                 'external
                 'shell
                 (project-doc-source-lines src)
                 (project-doc-source-meta src))]
    [else
     (doc-target (project-doc-source-name src)
                 (project-doc-source-kind src)
                 'shell
                 (project-doc-source-lines src)
                 (project-doc-source-meta src))]))

(define (docs-target-for-repl-name cfg name modules
                                   #:text [text #f]
                                   #:session-defs [session-defs (hash)]
                                   #:specs [specs '()]
                                   #:base-dir [base-dir (current-directory)]
                                   #:cache [cache #f])
  (define project-src (project-doc-source-for-repl-name cfg name))
  (cond
    [project-src
     (doc-target (project-doc-source-name project-src)
                 (project-doc-source-kind project-src)
                 'repl
                 (project-doc-source-lines project-src)
                 (project-doc-source-meta project-src))]
    [else
     (define racket-src
       (racket-doc-source-for-repl-name name modules
                                        #:text text
                                        #:session-defs session-defs
                                        #:specs specs
                                        #:base-dir base-dir
                                        #:cache cache))
     (doc-target (racket-doc-source-name racket-src)
                 (racket-doc-source-kind racket-src)
                 'repl
                 (racket-doc-source-lines racket-src)
                 (racket-doc-source-meta racket-src))]))

(define (docs-target-at mode line col cfg modules
                        #:text [text #f]
                        #:session-defs [session-defs (hash)]
                        #:specs [specs '()]
                        #:base-dir [base-dir (current-directory)]
                        #:cache [cache #f])
  (unless (memq mode '(shell repl))
    (error 'docs-target-at "expected shell or repl mode, got: ~s" mode))
  (define word
    (if (eq? mode 'shell)
        (shell-command-word-at line col)
        (repl-identifier-at line col)))
  (cond
    [(or (not word) (string=? word "")) #f]
    [(eq? mode 'shell) (docs-target-for-shell-name cfg word)]
    [else (docs-target-for-repl-name cfg word modules
                                     #:text text
                                     #:session-defs session-defs
                                     #:specs specs
                                     #:base-dir base-dir
                                     #:cache cache)]))
