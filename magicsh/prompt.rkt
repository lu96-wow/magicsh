#lang racket

;;; magicsh/prompt.rkt - prompt generator context, registry, and combinators
;;;
;;; A prompt is a Racket function:
;;;
;;;     prompt-context -> prompt-output
;;;
;;; A prompt-output is a plain string, a prompt-segment (text + optional
;;; foreground/background RGB color and attributes), or a list of outputs.
;;; Combinators preserve segmentation, so colored pieces can be composed with
;;; ordinary Racket functions and mixed with plain text.
;;;
;;; There is no prompt escape/template language.  Prompt generators are
;;; closures and live in racket-context's runtime cache (session-local, never
;;; snapshotted and never stored in config-env).  A generator may read the
;;; immutable prompt-context snapshot, including config-env/runtime-env and
;;; the full session, to use magicsh environment and shell s-expression APIs.

(require racket/date
         racket/path
         racket/string
         "env/config.rkt"
         "env/runtime.rkt"
         "env/effective.rkt"
         "racket/context.rkt")

(provide
 (struct-out prompt-context)
 prompt-rgb
 prompt-rgb?
 prompt-rgb-r
 prompt-rgb-g
 prompt-rgb-b
 prompt-color?
 prompt-segment
 prompt-segment?
 prompt-segment-text
 prompt-segment-fg
 prompt-segment-bg
 prompt-segment-attrs
 prompt-output?
 prompt-generator?
 prompt-generator-ref
 prompt-generator-set!
 prompt-generator-clear!
 default-prompt-generator
 default-shell-prompt
 default-repl-prompt

 ;; combinators
 prompt-text
 prompt-concat
 prompt-join
 prompt-if
 prompt-when
 prompt-map
 prompt-wrap
 prompt-format
 prompt-color
 prompt-style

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

;; ── styled prompt output ──────────────────────────────────────────────

;; RGB color for one prompt segment.  Components are checked in the public
;; constructor; `prompt-rgb?` values are converted to UI faces at display time.
(struct prompt-rgb-value (r g b) #:transparent)

(define (prompt-rgb r g b)
  (unless (and (exact-integer? r) (<= 0 r 255)
               (exact-integer? g) (<= 0 g 255)
               (exact-integer? b) (<= 0 b 255))
    (error 'prompt-rgb
           "RGB components must be exact integers in 0..255, got: ~s ~s ~s"
           r g b))
  (prompt-rgb-value r g b))

(define (prompt-rgb? v) (prompt-rgb-value? v))
(define prompt-rgb-r prompt-rgb-value-r)
(define prompt-rgb-g prompt-rgb-value-g)
(define prompt-rgb-b prompt-rgb-value-b)

;; A color may be #f, prompt-rgb, a theme color symbol, or a 0..255 color
;; index; these are normalized to semantic faces by ui/render/prompt.rkt.
(define (prompt-color? v)
  (or (not v)
      (prompt-rgb? v)
      (symbol? v)
      (and (exact-integer? v) (<= 0 v 255))))

(define (check-prompt-color who v)
  (unless (prompt-color? v)
    (error who
           "color must be #f, prompt-rgb, symbol, or 0..255 integer, got: ~s"
           v))
  v)

(struct prompt-segment-value (text fg bg attrs) #:transparent)

(define (check-prompt-attrs who attrs)
  (unless (and (list? attrs) (andmap symbol? attrs))
    (error who "attrs must be a list of symbols, got: ~s" attrs))
  attrs)

(define (prompt-segment text
                       #:fg [fg #f]
                       #:bg [bg #f]
                       #:attrs [attrs '()])
  (unless (string? text)
    (error 'prompt-segment "text must be a string, got: ~s" text))
  (check-prompt-color 'prompt-segment fg)
  (check-prompt-color 'prompt-segment bg)
  (check-prompt-attrs 'prompt-segment attrs)
  (prompt-segment-value text fg bg attrs))

(define (prompt-segment? v) (prompt-segment-value? v))
(define prompt-segment-text prompt-segment-value-text)
(define prompt-segment-fg prompt-segment-value-fg)
(define prompt-segment-bg prompt-segment-value-bg)
(define prompt-segment-attrs prompt-segment-value-attrs)

(define (prompt-output? v)
  (cond
    [(or (string? v) (prompt-segment? v)) #t]
    [(list? v) (andmap prompt-output? v)]
    [else #f]))

(define (scalar->string v)
  (cond
    [(string? v) v]
    [(bytes? v) (bytes->string/utf-8 v #\uFFFD)]
    [(symbol? v) (symbol->string v)]
    [else (format "~a" v)]))

(define (coerce-output who v)
  (cond
    [(or (string? v) (prompt-segment? v)) v]
    [(list? v)
     (unless (prompt-output? v)
       (error who "invalid prompt output: ~s" v))
     v]
    [else (scalar->string v)]))

(define (flatten-output v)
  (cond
    [(list? v) (append-map flatten-output v)]
    [else (list v)]))

(define (output->text v)
  (cond
    [(string? v) v]
    [(prompt-segment? v) (prompt-segment-text v)]
    [(list? v) (apply string-append (map output->text v))]
    [else (scalar->string v)]))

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
  (list
   (prompt-segment "magicsh" #:fg 'accent)
   (prompt-segment (string-append ":" (prompt-cwd ctx)) #:fg 'muted)
   (prompt-segment " $ " #:fg 'prompt)))

(define (default-repl-prompt _ctx)
  (list
   (prompt-segment "magicsh" #:fg 'accent)
   (prompt-segment "(repl)" #:fg 'accent)
   (prompt-segment "> " #:fg 'prompt)))

(define (default-prompt-generator mode)
  (if (eq? mode 'repl) default-repl-prompt default-shell-prompt))

;; ── value/part helpers ────────────────────────────────────────────────

(define (eval-part part ctx)
  (if (procedure? part)
      (part ctx)
      part))

(define (part->output part ctx)
  (coerce-output 'prompt (eval-part part ctx)))

(define (part->string part ctx)
  (output->text (part->output part ctx)))

(define (format-value v)
  (cond
    [(or (string? v) (number? v) (symbol? v) (char? v) (boolean? v)) v]
    [(prompt-segment? v) (prompt-segment-text v)]
    [(list? v) (output->text v)]
    [else v]))

;; ── combinators ───────────────────────────────────────────────────────

(define (prompt-text s)
  (unless (string? s)
    (error 'prompt-text "expected string, got: ~s" s))
  (λ (_ctx) s))

(define (prompt-concat . parts)
  (λ (ctx)
    (define vals
      (for/list ([p (in-list parts)])
        (part->output p ctx)))
    (cond
      [(andmap string? vals) (apply string-append vals)]
      [else (append-map flatten-output vals)])))

(define (prompt-join sep . parts)
  (unless (string? sep)
    (error 'prompt-join "separator must be a string, got: ~s" sep))
  (λ (ctx)
    (define vals
      (for/list ([p (in-list parts)])
        (part->output p ctx)))
    (cond
      [(andmap string? vals) (string-join vals sep)]
      [else
       (append*
        (for/list ([v (in-list vals)] [i (in-naturals)])
          (append (if (zero? i) '() (list sep))
                  (flatten-output v))))])))

(define (prompt-if pred then else)
  (unless (and (procedure? pred) (procedure-arity-includes? pred 1))
    (error 'prompt-if
           "predicate must be a procedure of one context argument, got: ~s" pred))
  (λ (ctx)
    (part->output (if (pred ctx) then else) ctx)))

(define (prompt-when pred then [else (prompt-text "")])
  (prompt-if pred then else))

(define (prompt-map proc part)
  (unless (and (procedure? proc) (procedure-arity-includes? proc 1))
    (error 'prompt-map
           "transform must be a procedure of one argument, got: ~s" proc))
  (λ (ctx)
    (coerce-output 'prompt-map (proc (eval-part part ctx)))))

(define (prompt-wrap pre post part)
  (λ (ctx)
    (define vals
      (list (part->output pre ctx)
            (part->output part ctx)
            (part->output post ctx)))
    (cond
      [(andmap string? vals) (apply string-append vals)]
      [else (append-map flatten-output vals)])))

(define (prompt-format fmt . parts)
  (unless (string? fmt)
    (error 'prompt-format "format string must be a string, got: ~s" fmt))
  (λ (ctx)
    (apply format fmt
           (for/list ([p (in-list parts)])
             (format-value (if (procedure? p) (p ctx) p))))))

(define (prompt-style part #:fg [fg #f] #:bg [bg #f] #:attrs [attrs '()])
  (check-prompt-color 'prompt-style fg)
  (check-prompt-color 'prompt-style bg)
  (check-prompt-attrs 'prompt-style attrs)
  (λ (ctx)
    (define out (part->output part ctx))
    (cond
      [(and (not fg) (not bg) (null? attrs)) out]
      [else
       (for/list ([piece (in-list (flatten-output out))])
         (cond
           [(string? piece)
            (prompt-segment piece #:fg fg #:bg bg #:attrs attrs)]
           [else
            (prompt-segment (prompt-segment-text piece)
                            #:fg (or fg (prompt-segment-fg piece))
                            #:bg (or bg (prompt-segment-bg piece))
                            #:attrs (remove-duplicates
                                     (append (prompt-segment-attrs piece) attrs)))]))])))

(define (prompt-color fg part)
  (check-prompt-color 'prompt-color fg)
  (prompt-style part #:fg fg))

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
    [else (scalar->string v)]))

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
