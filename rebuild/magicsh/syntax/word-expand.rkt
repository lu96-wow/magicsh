#lang racket

;;; rebuild/magicsh/syntax/word-expand.rkt - shell word expansion and field splitting
;;;
;;; Functional core: quote removal, parameter/command substitution, field
;;; splitting, and optional glob expansion via injected callbacks.  Expansion
;;; threads an immutable exp-state through each word piece.

(require racket/string
         "../ast/model.rkt")

(provide expand-word-token)

(define (wildcard-char? ch)
  (and (memv ch '(#\* #\? #\[)) #t))

(struct exp-state (fields cells started? glob?) #:transparent)

(define (mark-started st)
  (if (exp-state-started? st)
      st
      (exp-state (exp-state-fields st)
                 (exp-state-cells st)
                 #t
                 (exp-state-glob? st))))

(define (finish-field st no-split?)
  (if (exp-state-started? st)
      (exp-state
       (cons (list (list->string (map car (reverse (exp-state-cells st))))
                   (reverse (exp-state-cells st))
                   (exp-state-glob? st))
             (exp-state-fields st))
       '()
       no-split?
       #f)
      st))

(define (append-char st ch active?)
  (exp-state (exp-state-fields st)
             (cons (cons ch active?) (exp-state-cells st))
             #t
             (or (exp-state-glob? st)
                 (and active? (wildcard-char? ch)))))

(define (append-text st text active?)
  (for/fold ([st st]) ([ch (in-string text)])
    (append-char st ch active?)))

(define (append-split st text no-split?)
  (for/fold ([st st]) ([ch (in-string text)])
    (if (memv ch '(#\space #\tab #\newline #\return))
        (finish-field st no-split?)
        (append-char st ch #t))))

(define (emit-value st value split? no-split?)
  (if split?
      (append-split st value no-split?)
      (append-text (mark-started st) value #f)))

(define (expand-word-token wt [status 0] [lookup getenv]
                           #:cmdsub [cmdsub #f]
                           #:glob [glob #f]
                           #:no-split? [no-split? #f]
                           #:args [args '()])
  (define pieces (word-token-pieces wt))
  (define (positional-index name)
    (and (regexp-match? #px"^[0-9]+$" name)
         (string->number name)))
  (define at-only-no-args?
    (and (null? args)
         (ormap (λ (p) (and (var? p) (string=? (var-name p) "@"))) pieces)
         (andmap (λ (p)
                   (or (and (var? p) (string=? (var-name p) "@"))
                       (and (lit? p) (string=? (lit-text p) ""))))
                 pieces)))
  (define expand-tilde?
    (and (pair? pieces)
         (lit? (car pieces))
         (not (lit-quoted? (car pieces)))
         (string=? (lit-text (car pieces)) "~")
         (or (null? (cdr pieces))
             (and (lit? (cadr pieces))
                  (not (lit-quoted? (cadr pieces)))
                  (string-prefix? (lit-text (cadr pieces)) "/")))))
  (define (cmdsub-value p)
    (if cmdsub
        (cmdsub (cmdsub-source p))
        (error 'expand-word-token
               "command substitution requires a runtime context")))
  (define (emit-at st split?)
    (if no-split?
        (emit-value st (string-join args " ") #f no-split?)
        (let loop ([st st] [vs args])
          (cond
            [(null? vs) st]
            [else
             (define v (car vs))
             (define st* (if split?
                             (append-split st v no-split?)
                             (append-text (mark-started st) v #f)))
             (if (null? (cdr vs))
                 st*
                 (loop (finish-field st* no-split?) (cdr vs)))]))))
  (define (expand-piece st p)
    (cond
      [(lit? p)
       (define txt (lit-text p))
       (cond
         [(lit-quoted? p) (append-text (mark-started st) txt #f)]
         [(> (string-length txt) 0) (append-text st txt #t)]
         [else st])]
      [(var? p)
       (define name (var-name p))
       (define split? (and (var-split? p) (not no-split?)))
       (define (emit v) (emit-value st v split? no-split?))
       (cond
         [(string=? name "@") (emit-at st split?)]
         [(string=? name "*") (emit (string-join args " "))]
         [(string=? name "#") (emit (number->string (length args)))]
         [(positional-index name)
          => (λ (n)
               (emit (cond
                       [(= n 0) "magicsh"]
                       [(<= n (length args)) (list-ref args (sub1 n))]
                       [else ""])))]
         [else
          (emit (or (cond
                      [(string=? name "?") (number->string status)]
                      [else (lookup name)])
                    ""))])]
      [(cmdsub? p)
       (define split? (and (cmdsub-split? p) (not no-split?)))
       (emit-value st (cmdsub-value p) split? no-split?)]
      [else st]))

  (define initial
    (if expand-tilde?
        (append-text (mark-started
                      (exp-state '() '() no-split? #f))
                     (or (lookup "HOME") "") #f)
        (exp-state '() '() no-split? #f)))
  (define final
    (for/fold ([st initial])
              ([p (in-list (if expand-tilde? (cdr pieces) pieces))])
      (expand-piece st p)))
  (define final*
    (if at-only-no-args? final (finish-field final no-split?)))

  (define (escape-inactive-wildcards cells)
    (list->string
     (append*
      (for/list ([cell (in-list cells)])
        (define ch (car cell))
        (define active? (cdr cell))
        (if (and (wildcard-char? ch) (not active?))
            (list #\\ ch)
            (list ch))))))

  (define (field->strings f)
    (define text (car f))
    (define cells (cadr f))
    (define field-has-glob? (caddr f))
    (cond
      [(and field-has-glob? glob)
       (define matches (glob (escape-inactive-wildcards cells)))
       (if (null? matches) (list text) matches)]
      [else (list text)]))

  (append* (map field->strings (reverse (exp-state-fields final*)))))
