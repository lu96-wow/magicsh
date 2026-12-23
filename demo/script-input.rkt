#lang racket

;;; demo/script-input.rkt - programmatic tui input source for scripted demos
;;;
;;; Demo-side module only: magicsh core never depends on demo/.
;;;
;;; A script is a list of plain step values.  It is compiled to a timeline of
;;; (delay-ms . tui-event) pairs, and make-script-reader returns a procedure
;;; with the same contract as tui:read-event: block until the next event is
;;; due, then return one tui key/paste/resize event.

(require
 (only-in tui mods key-event paste-event resize-event)
 (only-in "../magicsh/editor/keymap.rkt" parse-key-spec))

(provide
 type-text press-key paste-text wait-ms resize-window
 make-script-reader steps->timeline)

(define no-mods (mods #f #f #f))

(define (type-text text) (list 'type text))
(define (press-key spec) (list 'key spec))
(define (paste-text text) (list 'paste text))
(define (wait-ms ms) (list 'wait ms))
(define (resize-window rows cols) (list 'resize rows cols))

(define (key-event-for spec)
  (cond
    [(char? spec) (key-event spec no-mods)]
    [else
     (define s (if (symbol? spec) (symbol->string spec) spec))
     (unless (string? s)
       (error 'press-key "expected key spec string or char, got: ~s" spec))
     (define-values (key mods*) (parse-key-spec s))
     (key-event key mods*)]))

(define (prepend-events acc events)
  ;; acc is reverse-chronological; events is chronological.
  (append (reverse events) acc))

(define (steps->timeline steps)
  (unless (list? steps)
    (error 'steps->timeline "expected list of script steps, got: ~s" steps))
  (define-values (rev-timeline _trailing-delay)
    (for/fold ([acc '()] [delay 0])
              ([step (in-list steps)])
      (unless (and (pair? step) (symbol? (car step)))
        (error 'steps->timeline "invalid script step: ~s" step))
      (define kind (car step))
      (cond
        [(eq? kind 'wait)
         (define ms (cadr step))
         (unless (and (integer? ms) (>= ms 0))
           (error 'steps->timeline "wait needs non-negative ms, got: ~s" ms))
         (values acc (+ delay ms))]

        [(eq? kind 'type)
         (define text (cadr step))
         (unless (string? text)
           (error 'steps->timeline "type needs a string, got: ~s" text))
         (define events
           (for/list ([ch (in-list (string->list text))]
                      [i (in-naturals)])
             (cons (if (zero? i) delay 0) (key-event ch no-mods))))
         (if (null? events)
             (values acc delay)
             (values (prepend-events acc events) 0))]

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

(define (make-script-reader steps)
  (define remaining (box (steps->timeline steps)))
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
