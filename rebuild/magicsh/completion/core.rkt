#lang racket

;;; rebuild/magicsh/completion/core.rkt
;;;
;;; Small functional completion core:
;;;   completion-request   what is being completed + explicit source snapshot
;;;   completion-candidate a candidate value with display/insert metadata
;;;   provider             (completion-request -> sequence of candidates)
;;;   a few combinators    map / filter / merge / fallback / guard / dispatch
;;;
;;; Providers are ordinary Racket functions.  The core is pure and does not
;;; know about windows, keys, menus, shell syntax, or global registries.

(require racket/list
         racket/sequence
         racket/string)

(provide
 (struct-out completion-request)
 (struct-out completion-candidate)
 (struct-out completion-result)
 candidate
 candidate-text
 candidate-insert-text
 candidate-display-text
 candidate-map
 candidate-key

 empty-provider
 from-list-provider
 map-provider
 filter-provider
 prefix-provider
 merge-provider
 fallback-provider
 guard-provider
 dispatch-provider
 run-completion)

;; mode     : 'shell | 'repl | ...
;; text     : full input text
;; line/col : cursor position (0-based)
;; prefix   : current partial token being completed
;; replace-start / replace-end : range in `line` to replace on accept
;; context  : parsed completion context (provider-specific pure data)
;; source   : explicit environment/capability snapshot (e.g. session)
(struct completion-request
  (mode text line col prefix replace-start replace-end context source)
  #:transparent)

;; text        : raw matching/display token (also the default dedupe key)
;; insert      : text inserted on accept; #f means use text
;; display     : text shown in the menu; #f means use text
;; description : optional human description
;; kind        : symbol category ('builtin 'function 'alias 'command ...)
;; priority    : lower number is preferred when deduping the same text
;; meta        : provider-specific data
(struct completion-candidate
  (text insert display description kind priority meta)
  #:transparent)

(struct completion-result
  (prefix replace-start replace-end candidates)
  #:transparent)

(define (candidate text
                   #:insert [insert #f]
                   #:display [display #f]
                   #:description [description #f]
                   #:kind [kind 'candidate]
                   #:priority [priority 0]
                   #:meta [meta (hash)])
  (unless (string? text)
    (error 'candidate "expected string text, got: ~s" text))
  (unless (symbol? kind)
    (error 'candidate "expected symbol kind, got: ~s" kind))
  (unless (and (integer? priority) (exact? priority))
    (error 'candidate "expected exact integer priority, got: ~s" priority))
  (completion-candidate text insert display description kind priority meta))

(define (candidate-text c)
  (completion-candidate-text c))

(define (candidate-insert-text c)
  (or (completion-candidate-insert c)
      (completion-candidate-text c)))

(define (candidate-display-text c)
  (or (completion-candidate-display c)
      (completion-candidate-text c)))

(define (candidate-key c)
  (completion-candidate-text c))

(define absent (gensym 'absent))

(define (candidate-map c
                       #:text [text absent]
                       #:insert [insert absent]
                       #:display [display absent]
                       #:description [description absent]
                       #:kind [kind absent]
                       #:priority [priority absent]
                       #:meta [meta absent])
  (unless (completion-candidate? c)
    (error 'candidate-map "expected completion-candidate, got: ~s" c))
  (struct-copy completion-candidate c
               [text (if (eq? text absent) (completion-candidate-text c) text)]
               [insert (if (eq? insert absent) (completion-candidate-insert c) insert)]
               [display (if (eq? display absent) (completion-candidate-display c) display)]
               [description (if (eq? description absent)
                                (completion-candidate-description c)
                                description)]
               [kind (if (eq? kind absent) (completion-candidate-kind c) kind)]
               [priority (if (eq? priority absent)
                             (completion-candidate-priority c)
                             priority)]
               [meta (if (eq? meta absent) (completion-candidate-meta c) meta)]))

;; ── providers ─────────────────────────────────────────────────────────

(define (empty-provider _req) '())

(define (from-list-provider items)
  (λ (_req)
    (for/list ([x (in-list items)])
      (if (completion-candidate? x) x (candidate (format "~a" x))))))

(define (provider-values provider req)
  (with-handlers ([exn:fail?
                   (λ (e)
                     (error 'completion-provider "provider failed: ~a" (exn-message e)))])
    (sequence->list (provider req))))

(define (map-provider f provider)
  (λ (req)
    (for/list ([c (in-list (provider-values provider req))])
      (f req c))))

(define (filter-provider pred provider)
  (λ (req)
    (for/list ([c (in-list (provider-values provider req))]
               #:when (pred req c))
      c)))

(define (prefix-provider provider [key candidate-key])
  (λ (req)
    (define prefix (completion-request-prefix req))
    (for/list ([c (in-list (provider-values provider req))]
               #:when (and (>= (string-length (key c)) (string-length prefix))
                           (string=? (substring (key c) 0 (string-length prefix))
                                     prefix)))
      c)))

(define (merge-provider . providers)
  (unless (pair? providers)
    (error 'merge-provider "expected at least one provider"))
  (λ (req)
    (append*
     (for/list ([p (in-list providers)])
       (provider-values p req)))))

(define (fallback-provider . providers)
  (unless (pair? providers)
    (error 'fallback-provider "expected at least one provider"))
  (λ (req)
    (let loop ([ps providers])
      (cond
        [(null? ps) '()]
        [else
         (define vals (provider-values (car ps) req))
         (if (pair? vals) vals (loop (cdr ps)))]))))

(define (guard-provider pred provider)
  (λ (req)
    (if (pred req)
        (provider-values provider req)
        '())))

(define (dispatch-provider key-fn branches #:else [fallback empty-provider])
  (define table
    (if (hash? branches)
        branches
        (for/hash ([p (in-list branches)]) (values (car p) (cdr p)))))
  (λ (req)
    (define key (key-fn req))
    (define p (hash-ref table key fallback))
    (provider-values p req)))

;; Run a provider and normalize its candidates:
;;   prefix filter -> dedupe (lowest priority wins) -> sort (priority,text) -> limit
(define (run-completion req provider #:limit [limit #f])
  (unless (completion-request? req)
    (error 'run-completion "expected completion-request, got: ~s" req))
  (define prefix (completion-request-prefix req))
  (define raw (provider-values provider req))
  (define matched
    (for/list ([c (in-list raw)]
               #:when (let ([t (candidate-key c)])
                        (and (>= (string-length t) (string-length prefix))
                             (string=? (substring t 0 (string-length prefix))
                                       prefix))))
      c))
  (define best (make-hash))
  (for ([c (in-list matched)])
    (define k (candidate-key c))
    (define old (hash-ref best k #f))
    (when (or (not old)
              (< (completion-candidate-priority c)
                 (completion-candidate-priority old)))
      (hash-set! best k c)))
  (define sorted
    (sort (hash-values best)
          (λ (a b)
            (define pa (completion-candidate-priority a))
            (define pb (completion-candidate-priority b))
            (cond
              [(not (= pa pb)) (< pa pb)]
              [else (string<? (candidate-display-text a)
                              (candidate-display-text b))]))))
  ;; The typed prefix itself is always the first candidate when completion has
  ;; anything to offer.  This makes Enter/accept on the first entry a no-op on
  ;; the input text, so a valid command that is not itself a completion
  ;; candidate is never silently replaced by an unwanted suggestion.
  (define with-prefix
    (cond
      [(or (string=? prefix "") (null? sorted)) sorted]
      [else
       (define rest
         (filter (λ (c) (not (string=? (candidate-text c) prefix)))
                 sorted))
       (cons (candidate prefix
                        #:kind 'prefix
                        #:priority -1
                        #:meta (hash 'prefix? #t))
             rest)]))
  (define limited
    (cond
      [(and limit (positive? limit) (> (length with-prefix) limit))
       (take with-prefix limit)]
      [else with-prefix]))
  (completion-result prefix
                     (completion-request-replace-start req)
                     (completion-request-replace-end req)
                     limited))
