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
;;;   'racket-library
;;;        -> async setup/xref + bluebox + HTML lookup

(require racket/list
         racket/path
         racket/string
         "../env/config.rkt"
         "../env/command-spec.rkt"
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
  (define segs '())
  (define seg-start 0)
  (define quote-ch #f)
  (define i 0)
  (define (flush! end)
    (unless (= seg-start end)
      (set! segs (cons (list seg-start end) segs))))
  (let loop ()
    (when (< i n)
      (define ch (string-ref line i))
      (cond
        [quote-ch
         (cond
           [(and (char=? ch #\\) (< (add1 i) n)) (set! i (+ i 2))]
           [(char=? ch quote-ch) (set! quote-ch #f) (set! i (add1 i))]
           [else (set! i (add1 i))])]
        [(and (char=? ch #\\) (< (add1 i) n)) (set! i (+ i 2))]
        [(or (char=? ch #\') (char=? ch #\"))
         (set! quote-ch ch) (set! i (add1 i))]
        [(delimiter? shell-command-ops ch)
         (flush! i)
         (set! i (add1 i))
         (set! seg-start i)]
        [else (set! i (add1 i))])
      (loop)))
  (flush! n)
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

(define (docs-target-for-sexp-name cfg name modules)
  (define sym (with-handlers ([exn? (λ (_) #f)])
                (string->symbol name)))
  (define spec (and sym (config-env-def cfg sym)))
  (cond
    [spec
     (define lines (command-spec-local-lines spec))
     (if lines
         (local-target name (command-spec-kind spec) 'sexp lines
                       (hash 'def sym))
         (doc-target name 'racket-library 'sexp #f
                     (hash 'modules modules)))]
    [(sexp-builtin-doc-lines name)
     => (λ (lines)
          (local-target name 'sexp-builtin 'sexp lines (hash)))]
    [else
     (define mods
       (remove-duplicates
        (append (list 'racket/base 'racket)
                (filter (λ (m) (or (symbol? m) (pair? m))) modules))))
     (doc-target name 'racket-library 'sexp #f
                 (hash 'modules mods))]))

(define (docs-target-at mode line col cfg modules)
  (unless (memq mode '(shell sexp))
    (error 'docs-target-at "expected shell or sexp mode, got: ~s" mode))
  (define word
    (if (eq? mode 'shell)
        (shell-command-word-at line col)
        (sexp-identifier-at line col)))
  (cond
    [(or (not word) (string=? word "")) #f]
    [(eq? mode 'shell) (docs-target-for-shell-name cfg word)]
    [else (docs-target-for-sexp-name cfg word modules)]))
