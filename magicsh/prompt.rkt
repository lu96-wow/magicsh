#lang racket

;;; magicsh/prompt.rkt - prompt generator context, registry, and combinators
;;;
;;; A prompt is a Racket function:
;;;
;;;     prompt-context -> string
;;;
;;; It is evaluated by the UI prompt sync immediately before the prompt is
;;; displayed.  There is no prompt escape/template language: users compose
;;; these functions with ordinary Racket and the small set of helpers below.
;;;
;;; Prompt generators are closures, so they live in racket-context's runtime
;;; cache (session-local, never snapshotted and never stored in config-env).
;;; A generator may read the immutable prompt-context snapshot, including the
;;; config-env/runtime-env and full session, to use magicsh environment and
;;; shell s-expression APIs.

(require racket/date
         racket/path
         racket/string
         "env/config.rkt"
         "env/runtime.rkt"
         "env/effective.rkt"
         "racket/context.rkt")

(provide
 (struct-out prompt-context)
 prompt-generator?
 prompt-generator-ref
 prompt-generator-set!
 prompt-generator-clear!
 default-prompt-generator
 default-shell-prompt
 default-repl-prompt

 ;; combinators: prompt functions are values; literals are also accepted where
 ;; a helper evaluates a prompt part.
 prompt-text
 prompt-concat
 prompt-join
 prompt-if
 prompt-when
 prompt-map
 prompt-wrap
 prompt-format

 ;; state readers
 prompt-cwd
 prompt-cwd-short
 prompt-cwd-base
 prompt-previous-cwd
 prompt-previous-cwd-short
 prompt-status
 prompt-mode
 prompt-shell-name
 prompt-user
 prompt-host
 prompt-now
 prompt-var)

;; ── prompt context ────────────────────────────────────────────────────

;; The context is a snapshot captured at prompt-sync time.  `status` is the
;; last user command status; prompt generation itself never overwrites it.
(struct prompt-context
  (mode            ; 'shell | 'repl
   cwd             ; string
   previous-cwd    ; string ("" when absent)
   status          ; exact integer
   shell-name      ; string
   user            ; string
   host            ; string
   now             ; date
   config-env      ; config-env
   runtime-env     ; runtime-env
   session         ; session or #f
   run-string)     ; (spec -> string) or #f; captured shell-s-exp runner
  #:transparent)

;; ── generator registry (racket-context runtime cache) ─────────────────

(define prompt-generators-key 'prompt-generators)

(define (prompt-generator? v)
  (and (procedure? v) (procedure-arity-includes? v 1)))

(define (check-generator who v)
  (unless (prompt-generator? v)
    (error who "expected a procedure accepting one prompt-context argument, got: ~s" v))
  v)

(define (prompt-generators rctx)
  (define h (racket-context-cache-ref rctx prompt-generators-key #f))
  (and (hash? h) h))

(define (prompt-generator-ref rctx mode)
  (define h (prompt-generators rctx))
  (and h (hash-ref h mode #f)))

(define (prompt-generator-set! rctx mode gen)
  (unless (memq mode '(shell repl))
    (error 'prompt-generator-set! "mode must be 'shell or 'repl, got: ~s" mode))
  (check-generator 'prompt-generator-set! gen)
  (define h (or (prompt-generators rctx) (hash)))
  (racket-context-cache-set! rctx prompt-generators-key
                            (hash-set h mode gen))
  gen)

(define (prompt-generator-clear! rctx [mode #f])
  (define h (prompt-generators rctx))
  (cond
    [(not h) (void)]
    [mode
     (racket-context-cache-set! rctx prompt-generators-key (hash-remove h mode))
     (void)]
    [else
     (racket-context-cache-set! rctx prompt-generators-key (hash))
     (void)]))

;; ── defaults ──────────────────────────────────────────────────────────

(define (default-shell-prompt ctx)
  (string-append "magicsh:" (prompt-cwd ctx) " $ "))

(define (default-repl-prompt _ctx)
  "magicsh(repl)> ")

(define (default-prompt-generator mode)
  (if (eq? mode 'repl) default-repl-prompt default-shell-prompt))

;; ── value/part helpers ────────────────────────────────────────────────

(define (stringify-value v)
  (cond
    [(string? v) v]
    [(bytes? v) (bytes->string/utf-8 v #\uFFFD)]
    [(symbol? v) (symbol->string v)]
    [else (format "~a" v)]))

(define (eval-part part ctx)
  (if (procedure? part)
      (part ctx)
      part))

(define (part->string part ctx)
  (stringify-value (eval-part part ctx)))

;; ── combinators ───────────────────────────────────────────────────────

(define (prompt-text s)
  (unless (string? s)
    (error 'prompt-text "expected string, got: ~s" s))
  (λ (_ctx) s))

(define (prompt-concat . parts)
  (λ (ctx)
    (apply string-append
           (for/list ([p (in-list parts)])
             (part->string p ctx)))))

(define (prompt-join sep . parts)
  (unless (string? sep)
    (error 'prompt-join "separator must be a string, got: ~s" sep))
  (λ (ctx)
    (string-join
     (for/list ([p (in-list parts)])
       (part->string p ctx))
     sep)))

(define (prompt-if pred then else)
  (unless (and (procedure? pred) (procedure-arity-includes? pred 1))
    (error 'prompt-if
           "predicate must be a procedure of one context argument, got: ~s" pred))
  (λ (ctx)
    (part->string (if (pred ctx) then else) ctx)))

(define (prompt-when pred then [else (prompt-text "")])
  (prompt-if pred then else))

(define (prompt-map proc part)
  (unless (and (procedure? proc) (procedure-arity-includes? proc 1))
    (error 'prompt-map
           "transform must be a procedure of one argument, got: ~s" proc))
  (λ (ctx)
    (stringify-value (proc (eval-part part ctx)))))

(define (prompt-wrap pre post part)
  (λ (ctx)
    (string-append (part->string pre ctx)
                   (part->string part ctx)
                   (part->string post ctx))))

(define (prompt-format fmt . parts)
  (unless (string? fmt)
    (error 'prompt-format "format string must be a string, got: ~s" fmt))
  (λ (ctx)
    (apply format fmt
           (for/list ([p (in-list parts)])
             (if (procedure? p) (p ctx) p)))))

;; ── state readers ─────────────────────────────────────────────────────

(define (path-string p)
  (cond
    [(string? p) p]
    [(path? p) (path->string p)]
    [else (format "~a" p)]))

(define (prompt-cwd ctx)
  (path-string (prompt-context-cwd ctx)))

(define (strip-trailing-slash s)
  (let loop ([s s])
    (if (and (> (string-length s) 1)
             (char=? (string-ref s (sub1 (string-length s))) #\/))
        (loop (substring s 0 (sub1 (string-length s))))
        s)))

(define (shell-var-string cfg rt name)
  (define v (shell-var-ref cfg rt name))
  (cond
    [(not v) #f]
    [(string? v) v]
    [else (stringify-value v)]))

(define (home-dir ctx)
  (define h (shell-var-string (prompt-context-config-env ctx)
                              (prompt-context-runtime-env ctx)
                              "HOME"))
  (and h (not (string=? h "")) (strip-trailing-slash h)))

(define (shorten-home ctx p)
  (define home (home-dir ctx))
  (cond
    [(not home) p]
    [else
     (define pp (strip-trailing-slash p))
     (cond
       [(string=? pp home) "~"]
       [(and (> (string-length pp) (string-length home))
             (string=? (substring pp 0 (string-length home)) home)
             (char=? (string-ref pp (string-length home)) #\/))
        (string-append "~" (substring pp (string-length home)))]
       [else p])]))

(define (prompt-cwd-short ctx)
  (shorten-home ctx (prompt-cwd ctx)))

(define (prompt-cwd-base ctx)
  (define p (prompt-cwd ctx))
  (define-values (_base name _dir?) (split-path p))
  (if (path? name)
      (path->string name)
      p))

(define (prompt-previous-cwd ctx)
  (path-string (prompt-context-previous-cwd ctx)))

(define (prompt-previous-cwd-short ctx)
  (shorten-home ctx (prompt-previous-cwd ctx)))

(define (prompt-status ctx)
  (prompt-context-status ctx))

(define (prompt-mode ctx)
  (prompt-context-mode ctx))

(define (prompt-shell-name ctx)
  (prompt-context-shell-name ctx))

(define (prompt-user ctx)
  (prompt-context-user ctx))

(define (prompt-host ctx)
  (prompt-context-host ctx))

(define (zero-pad n width)
  (define s (number->string n))
  (string-append (make-string (max 0 (- width (string-length s))) #\0) s))

(define (prompt-now ctx [fmt #f])
  (define d (prompt-context-now ctx))
  (cond
    [(not fmt)
     (format "~a-~a-~a ~a:~a:~a"
             (zero-pad (date-year d) 4)
             (zero-pad (date-month d) 2)
             (zero-pad (date-day d) 2)
             (zero-pad (date-hour d) 2)
             (zero-pad (date-minute d) 2)
             (zero-pad (date-second d) 2))]
    [else
     (format fmt
             (date-year d) (date-month d) (date-day d)
             (date-hour d) (date-minute d) (date-second d))]))

(define (prompt-var ctx name [default ""])
  (unless (and (string? name) (positive? (string-length name)))
    (error 'prompt-var "variable name must be a non-empty string, got: ~s" name))
  (define v (shell-var-string (prompt-context-config-env ctx)
                              (prompt-context-runtime-env ctx)
                              name))
  (or v default))
