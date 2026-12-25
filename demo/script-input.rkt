#lang racket

;;; demo/script-input.rkt - programmatic tui input builders for scripted demos
;;;
;;; Demo-side module only: magicsh core never depends on demo/.
;;;
;;; A script is a flat list of steps built with build-* helpers.  Steps are
;;; compiled to a timeline of (delay-ms . tui-event) pairs, and
;;; make-script-reader returns a procedure with the same contract as
;;; tui:read-event: block until the next event is due, then return one tui
;;; key/paste/resize event.

(require racket/list
         racket/string
         (only-in tui mods key-event paste-event resize-event)
         (only-in "../magicsh/editor/keymap.rkt" parse-key-spec))

(provide
 default-typing-delay-ms
 build-script script-steps
 build-wait build-key build-keys build-backspaces
 build-text build-line build-code-form
 build-paste build-resize
 steps->timeline make-script-reader)

(define default-typing-delay-ms 35)
(define line-enter-delay-ms 160)
(define code-line-delay-ms 16)
(define no-mods (mods #f #f #f))

(define step-kinds '(wait type key paste resize))

(define (script-step? v)
  (and (pair? v) (memq (car v) step-kinds) #t))

(define (flatten-script v)
  (cond
    [(script-step? v) (list v)]
    [(list? v) (append-map flatten-script v)]
    [else (error 'build-script "invalid script item: ~s" v)]))

;; build-script : any ... -> (listof step)
;; Accepts steps and/or nested script fragments and returns one flat script.
(define (build-script . parts)
  (append-map flatten-script parts))

;; Return the validated flat step list of a script (for replay/debug tools).
(define (script-steps script)
  (flatten-script script))

(define (build-wait ms)
  (unless (and (integer? ms) (>= ms 0))
    (error 'build-wait "expected non-negative milliseconds, got: ~s" ms))
  (list 'wait ms))

(define (build-text text [char-delay-ms default-typing-delay-ms])
  (unless (string? text)
    (error 'build-text "expected string, got: ~s" text))
  (unless (and (integer? char-delay-ms) (>= char-delay-ms 0))
    (error 'build-text "expected non-negative char delay, got: ~s" char-delay-ms))
  (list 'type text char-delay-ms))

(define (key-event-for spec)
  (cond
    [(char? spec) (key-event spec no-mods)]
    [else
     (define s (if (symbol? spec) (symbol->string spec) spec))
     (unless (string? s)
       (error 'build-key "expected key spec string, symbol or char, got: ~s" spec))
     (define-values (key mods*) (parse-key-spec s))
     (key-event key mods*)]))

(define (build-key spec)
  (list 'key spec))

(define (build-keys . specs)
  (for/list ([spec (in-list specs)])
    (build-key spec)))

;; Human-like editing helper: press Backspace n times with a short cadence.
(define (build-backspaces n [delay-ms 24])
  (unless (and (integer? n) (>= n 0))
    (error 'build-backspaces "expected non-negative count, got: ~s" n))
  (unless (and (integer? delay-ms) (>= delay-ms 0))
    (error 'build-backspaces "expected non-negative delay, got: ~s" delay-ms))
  (build-script
   (for/list ([_ (in-range n)])
     (list (build-wait delay-ms) (build-key "backspace")))))

(define (build-paste text)
  (unless (string? text)
    (error 'build-paste "expected string, got: ~s" text))
  (list 'paste text))

(define (build-resize rows cols)
  (unless (and (exact-positive-integer? rows)
               (exact-positive-integer? cols))
    (error 'build-resize "expected positive rows/cols, got: ~s ~s" rows cols))
  (list 'resize rows cols))

;; Type a line, pause briefly, then submit it with Enter.
(define (build-line text [char-delay-ms default-typing-delay-ms])
  (build-script
   (build-text text char-delay-ms)
   (build-wait line-enter-delay-ms)
   (build-key "enter")))

;; ── multi-line Racket code input ──────────────────────────────────────

(define (split-leading-indent line)
  (define n (string-length line))
  (let loop ([i 0])
    (if (and (< i n)
             (let ([ch (string-ref line i)])
               (or (char=? ch #\space) (char=? ch #\tab))))
        (loop (add1 i))
        (values (substring line 0 i) (substring line i)))))

(define (common-prefix-length a b)
  (define limit (min (string-length a) (string-length b)))
  (let loop ([i 0])
    (if (and (< i limit)
             (char=? (string-ref a i) (string-ref b i)))
        (loop (add1 i))
        i)))

(define (code-form-lines code)
  (define raw
    (cond
      [(string? code) (string-split code "\n" #:trim? #f)]
      [(and (list? code) (andmap string? code)) code]
      [else
       (error 'build-code-form
              "expected a string or list of strings, got: ~s" code)]))
  ;; A trailing newline in a string literal is a terminator, not an empty line.
  (cond
    [(string? code)
     (let strip ([ls raw])
       (if (and (pair? ls)
                (string=? (last ls) ""))
           (strip (drop-right ls 1))
           ls))]
    [else raw]))

(define (indent-transition-steps from-indent to-indent char-delay-ms)
  (define common (common-prefix-length from-indent to-indent))
  (define remove-count (- (string-length from-indent) common))
  (define add-indent (substring to-indent common))
  (build-script
   (for/list ([_ (in-range remove-count)])
     (build-script
      (build-wait (min code-line-delay-ms char-delay-ms))
      (build-key "backspace")))
   (if (string=? add-indent "")
       '()
       (build-text add-indent char-delay-ms))))

;; Type a complete multi-line Racket form and submit it with Enter.
;;
;; The source keeps human-readable indentation, but the editor already copies
;; the previous line's leading whitespace when Enter inserts a newline.  This
;; builder therefore presses Enter for every line break and only emits the
;; indentation delta (extra spaces or Backspaces) before each continuation
;; line.  Accepts a newline-separated string or a list of source lines.
(define (build-code-form code [char-delay-ms default-typing-delay-ms])
  (unless (and (integer? char-delay-ms) (>= char-delay-ms 0))
    (error 'build-code-form
           "expected non-negative char delay, got: ~s" char-delay-ms))
  (define lines (code-form-lines code))
  (when (null? lines)
    (error 'build-code-form "expected at least one line of code"))
  (define count (length lines))
  (build-script
   (for/list ([line (in-list lines)] [i (in-naturals)])
     (define-values (indent content) (split-leading-indent line))
     (define prev-indent
       (if (zero? i)
           ""
           (let-values ([(prev _) (split-leading-indent
                                   (list-ref lines (sub1 i)))])
             prev)))
     (define last? (= i (sub1 count)))
     (build-script
      (if (zero? i)
          (if (string=? indent "")
              '()
              (build-text indent char-delay-ms))
          (indent-transition-steps prev-indent indent char-delay-ms))
      (build-text content char-delay-ms)
      (if last?
          (build-script
           (build-wait line-enter-delay-ms)
           (build-key "enter"))
          (build-script
           (build-wait code-line-delay-ms)
           (build-key "enter")
           (build-wait code-line-delay-ms)))))))

(define (prepend-events acc events)
  ;; acc is reverse-chronological; events is chronological.
  (append (reverse events) acc))

(define (compile-type-step step delay)
  (define text (cadr step))
  (define char-delay
    (cond
      [(and (pair? (cddr step)) (integer? (caddr step))) (caddr step)]
      [(and (pair? (cddr step)) (not (integer? (caddr step))))
       (error 'steps->timeline "type char delay must be an integer: ~s"
              (caddr step))]
      [else default-typing-delay-ms]))
  (unless (and (integer? char-delay) (>= char-delay 0))
    (error 'steps->timeline "type char delay must be non-negative: ~s" char-delay))
  (define chars (string->list text))
  (cond
    [(null? chars) (values '() delay)]
    [else
     (define events
       (for/list ([ch (in-list chars)]
                  [i (in-naturals)])
         (cons (if (zero? i) delay char-delay)
               (key-event ch no-mods))))
     (values events 0)]))

(define (steps->timeline script)
  (define steps (script-steps script))
  (define-values (rev-timeline _trailing-delay)
    (for/fold ([acc '()] [delay 0])
              ([step (in-list steps)])
      (define kind (car step))
      (cond
        [(eq? kind 'wait)
         (define ms (cadr step))
         (unless (and (integer? ms) (>= ms 0))
           (error 'steps->timeline "wait needs non-negative ms, got: ~s" ms))
         (values acc (+ delay ms))]

        [(eq? kind 'type)
         (define-values (events delay*)
           (compile-type-step step delay))
         (if (null? events)
             (values acc delay*)
             (values (prepend-events acc events) delay*))]

        [(eq? kind 'key)
         (values (cons (cons delay (key-event-for (cadr step))) acc) 0)]

        [(eq? kind 'paste)
         (define text (cadr step))
         (unless (string? text)
           (error 'steps->timeline "paste needs a string, got: ~s" text))
         (values
          (cons (cons delay
                      (paste-event (string->bytes/utf-8 text) text))
                acc)
          0)]

        [(eq? kind 'resize)
         (define rows (cadr step))
         (define cols (caddr step))
         (unless (and (exact-positive-integer? rows)
                      (exact-positive-integer? cols))
           (error 'steps->timeline "resize needs positive rows/cols, got: ~s ~s"
                  rows cols))
         (values (cons (cons delay (resize-event rows cols)) acc) 0)]

        [else
         (error 'steps->timeline "unknown script step: ~s" kind)])))
  (reverse rev-timeline))

(define (make-script-reader script)
  (define remaining (box (steps->timeline script)))
  (define idle-sem (make-semaphore 0))
  (λ ()
    (define timeline (unbox remaining))
    (cond
      [(null? timeline)
       ;; Like an idle keyboard: no more events.  Block instead of spinning;
       ;; scripts should end with an exit command (or the process is closed).
       (semaphore-wait idle-sem)
       (error 'script-reader "stopped")]
      [else
       (define item (car timeline))
       (set-box! remaining (cdr timeline))
       (define delay-ms (car item))
       (when (positive? delay-ms)
         (sleep (/ delay-ms 1000.0)))
       (cdr item)])))

(module+ main
  (displayln "demo/script-input.rkt is a library module (programmatic input builders).")
  (displayln "Run the scripted TUI demo instead:  racket demo/tui-demo.rkt")
  (displayln "Or via the build script:          racket build.rkt run-tui-demo"))
