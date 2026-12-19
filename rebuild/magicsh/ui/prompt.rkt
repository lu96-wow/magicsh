#lang racket

;;; rebuild/magicsh/ui/prompt.rkt - configurable prompt values and style normalization
;;;
;;; Responsibility:
;;;   * hold the prompt configuration (shell + s-exp mode)
;;;   * normalize user prompt specs into styled-line (semantic faces, no ANSI)
;;;
;;; A prompt spec may be:
;;;   * a plain string
;;;   * a string/bytes containing ANSI SGR sequences, e.g. produced by
;;;     racket-tui's format-rgb-fg / format-256-fg / format-bold helpers
;;;   * a list of tui/char ops produced by the char-backend format-* helpers
;;;   * a styled-line value (face/color API)
;;;   * a zero-argument procedure returning any of the above (dynamic prompt)
;;;
;;; ANSI/ops are parsed once when the prompt is synced, converted into the
;;; semantic face model, and serialized to bytes only at render/sink.rkt.

(require racket/list
         (prefix-in tui: tui/base-char/screen/ops)
         "styled.rkt")

(provide
 (struct-out prompt-config)
 make-prompt-config
 default-prompt-config
 current-prompt-config
 prompt-spec?
 prompt-spec->styled-line
 ansi->styled-line
 tui-ops->styled-line)

;; ── prompt config ─────────────────────────────────────────────────────

(define (prompt-spec? v)
  (cond
    [(string? v) #t]
    [(bytes? v) #t]
    [(styled-line? v) #t]
    [(tui:op? v) #t]
    [(procedure? v) #t]
    [(list? v) (andmap tui:op? v)]
    [else #f]))

(struct prompt-config (shell-prompt sexp-prompt) #:transparent)

(define (check-prompt-spec who v)
  (unless (prompt-spec? v)
    (error who "invalid prompt spec: ~s" v))
  v)

(define (make-prompt-config #:shell-prompt [shell-prompt "$ "]
                            #:sexp-prompt [sexp-prompt "magicsh(sexp)> "])
  (check-prompt-spec 'make-prompt-config shell-prompt)
  (check-prompt-spec 'make-prompt-config sexp-prompt)
  (prompt-config shell-prompt sexp-prompt))

(define default-prompt-config
  (make-prompt-config #:shell-prompt "$ "
                      #:sexp-prompt "magicsh(sexp)> "))

(define current-prompt-config (make-parameter default-prompt-config))

;; ── style state shared by ANSI and tui-char op conversion ─────────────

(define color-names
  '#(black red green yellow blue magenta cyan white))

(define (index->color n)
  (cond
    [(and (exact-integer? n) (<= 0 n 7)) (vector-ref color-names n)]
    [(and (exact-integer? n) (<= 8 n 15))
     (string->symbol
      (string-append "bright-"
                     (symbol->string (vector-ref color-names (- n 8)))))]
    [else n]))

(struct pstate (fg bg attrs out) #:mutable)

(define (make-pstate) (pstate #f #f '() '()))

(define (attr-set? ps a) (and (memq a (pstate-attrs ps)) #t))

(define (add-attr! ps a)
  (unless (attr-set? ps a)
    (set-pstate-attrs! ps (cons a (pstate-attrs ps)))))

(define (remove-attr! ps a)
  (set-pstate-attrs! ps (remq a (pstate-attrs ps))))

(define (pstate-face ps)
  (define fg (pstate-fg ps))
  (define bg (pstate-bg ps))
  (define attrs (pstate-attrs ps))
  (and (or fg bg (pair? attrs))
       (face fg bg (reverse attrs))))

(define (pstate-emit! ps ch)
  (set-pstate-out! ps (cons (cons ch (pstate-face ps)) (pstate-out ps))))

(define (pstate-emit-string! ps s)
  (for ([ch (in-string s)]) (pstate-emit! ps ch)))

(define (parse-extended-color ps-list)
  ;; ps-list starts after the 38/48 parameter
  (cond
    [(and (pair? ps-list) (eqv? (car ps-list) 5) (pair? (cdr ps-list)))
     (values (index->color (or (cadr ps-list) 0)) (cddr ps-list))]
    [(and (pair? ps-list) (eqv? (car ps-list) 2) (>= (length ps-list) 4))
     (define r (or (cadr ps-list) 0))
     (define g (or (caddr ps-list) 0))
     (define b (or (cadddr ps-list) 0))
     (values (rgb r g b) (cddddr ps-list))]
    [else (values #f (if (pair? ps-list) (cdr ps-list) '()))]))

(define (pstate-apply-sgr! ps params)
  (let loop ([ps-list (if (null? params) (list 0) params)])
    (unless (null? ps-list)
      (define v (or (car ps-list) 0))
      (define rest (cdr ps-list))
      (cond
        [(= v 0)
         (set-pstate-fg! ps #f)
         (set-pstate-bg! ps #f)
         (set-pstate-attrs! ps '())
         (loop rest)]
        [(= v 1) (add-attr! ps 'bold) (loop rest)]
        [(= v 2) (add-attr! ps 'dim) (loop rest)]
        [(= v 3) (add-attr! ps 'italic) (loop rest)]
        [(= v 4) (add-attr! ps 'underline) (loop rest)]
        [(= v 7) (add-attr! ps 'reverse) (loop rest)]
        [(= v 22)
         (remove-attr! ps 'bold)
         (remove-attr! ps 'dim)
         (loop rest)]
        [(= v 23) (remove-attr! ps 'italic) (loop rest)]
        [(= v 24) (remove-attr! ps 'underline) (loop rest)]
        [(= v 27) (remove-attr! ps 'reverse) (loop rest)]
        [(= v 39) (set-pstate-fg! ps #f) (loop rest)]
        [(= v 49) (set-pstate-bg! ps #f) (loop rest)]
        [(and (>= v 30) (<= v 37))
         (set-pstate-fg! ps (index->color (- v 30)))
         (loop rest)]
        [(and (>= v 90) (<= v 97))
         (set-pstate-fg! ps (index->color (+ 8 (- v 90))))
         (loop rest)]
        [(and (>= v 40) (<= v 47))
         (set-pstate-bg! ps (index->color (- v 40)))
         (loop rest)]
        [(and (>= v 100) (<= v 107))
         (set-pstate-bg! ps (index->color (+ 8 (- v 100))))
         (loop rest)]
        [(= v 38)
         (define-values (color rest*)
           (parse-extended-color rest))
         (when color (set-pstate-fg! ps color))
         (loop rest*)]
        [(= v 48)
         (define-values (color rest*)
           (parse-extended-color rest))
         (when color (set-pstate-bg! ps color))
         (loop rest*)]
        [else (loop rest)]))))

(define (pstate->styled-line ps)
  (define cells (reverse (pstate-out ps)))
  (define text (list->string (map car cells)))
  (define faces-list (map cdr cells))
  (define faces
    (and (ormap values faces-list)
         (list->vector faces-list)))
  (styled-line text faces))

;; ── ANSI input ────────────────────────────────────────────────────────

(define (scan-csi s start)
  ;; start points just after "ESC [".  Returns (values params-list end-index)
  ;; where end-index is the index after the final byte.
  (define n (string-length s))
  (let loop ([j start] [params '()] [cur #f] [seen? #f])
    (cond
      [(>= j n) (values #f n)]
      [else
       (define ch (string-ref s j))
       (define code (char->integer ch))
       (cond
         [(<= 48 code 57)
          (loop (add1 j) params (+ (* (or cur 0) 10) (- code 48)) #t)]
         [(= code 59)
          (loop (add1 j)
                (append params (list (if seen? cur #f)))
                #f #f)]
         [(and (>= code 64) (<= code 126))
          (define ps (if seen? (append params (list cur)) params))
          (values (cons ch ps) (add1 j))]
         [else (loop (add1 j) params cur seen?)])])))

(define (skip-osc s start)
  (define n (string-length s))
  (let loop ([j start])
    (cond
      [(>= j n) n]
      [(char=? (string-ref s j) #\u0007) (add1 j)]
      [(and (char=? (string-ref s j) #\u001b)
            (< (add1 j) n)
            (char=? (string-ref s (add1 j)) #\\))
       (+ j 2)]
      [else (loop (add1 j))])))

(define (ansi->styled-line s)
  (unless (string? s) (error 'ansi->styled-line "expected string"))
  (define ps (make-pstate))
  (define n (string-length s))
  (let loop ([i 0])
    (when (< i n)
      (define ch (string-ref s i))
      (cond
        [(char=? ch #\u001b)
         (cond
           [(>= (add1 i) n) (loop n)]
           [else
            (define next (string-ref s (add1 i)))
            (cond
              [(char=? next #\[)
               (define-values (result end) (scan-csi s (+ i 2)))
               (cond
                 [(and result (char=? (car result) #\m))
                  (pstate-apply-sgr! ps (cdr result))
                  (loop end)]
                 [else (loop end)])]
              [(char=? next #\])
               (loop (skip-osc s (+ i 2)))]
              [else (loop (+ i 2))])])]
        [else
         (pstate-emit! ps ch)
         (loop (add1 i))])))
  (pstate->styled-line ps))

;; ── racket-tui char-backend ops input ─────────────────────────────────

(define (op-args->string args)
  (cond
    [(null? args) ""]
    [else
     (define v (car args))
     (define s
       (cond
         [(string? v) v]
         [(bytes? v) (bytes->string/utf-8 v)]
         [(char? v) (string v)]
         [else (format "~a" v)]))
     (if (null? (cdr args))
         s
         (string-append s (op-args->string (cdr args))))]))

(define (tui-ops->styled-line ops)
  (unless (andmap tui:op? ops)
    (error 'tui-ops->styled-line "expected list of tui/char ops"))
  (define ps (make-pstate))
  (for ([o (in-list ops)])
    (case (tui:op-kind o)
      [(text) (pstate-emit-string! ps (op-args->string (tui:op-args o)))]
      [(sgr) (pstate-apply-sgr! ps (tui:op-args o))]
      [else (void)]))
  (pstate->styled-line ps))

;; ── prompt spec normalization ─────────────────────────────────────────

(define (ensure-single-line who l)
  (define text (styled-line->string l))
  (when (regexp-match? #rx"[\r\n]" text)
    (error who "prompt must be a single line"))
  l)

(define (prompt-spec->styled-line spec)
  (define l
    (cond
      [(styled-line? spec) spec]
      [(procedure? spec) (prompt-spec->styled-line (spec))]
      [(string? spec)
       (if (string-contains? spec "\u001b")
           (ansi->styled-line spec)
           (styled-line-from-string spec #f))]
      [(bytes? spec)
       (ansi->styled-line (bytes->string/utf-8 spec))]
      [(tui:op? spec) (tui-ops->styled-line (list spec))]
      [(and (list? spec) (andmap tui:op? spec))
       (tui-ops->styled-line spec)]
      [else
       (error 'prompt-spec->styled-line "invalid prompt spec: ~s" spec)]))
  (ensure-single-line 'prompt-spec->styled-line l))
