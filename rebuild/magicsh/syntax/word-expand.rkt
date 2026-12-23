#lang racket

;;; rebuild/magicsh/syntax/word-expand.rkt - shell word expansion and field splitting
;;;
;;; Functional core: quote removal, parameter/command substitution, parameter
;;; expansion operators (${var:-word}, ${#var}, ${var#pat}, ...), field
;;; splitting (IFS-aware), and optional glob expansion via injected callbacks.
;;; Expansion threads an immutable exp-state through each word piece.

(require racket/list
         racket/string
         "../ast/model.rkt"
         "../posix/pattern.rkt"
         "lexer.rkt"
         "arithmetic.rkt")

(provide expand-word-token expand-word-token/result
         (struct-out shell-expansion-error)
         raise-expansion-error!)

;; Fatal expansion error (nounset, ${var:?}, etc.).  `status` is the shell
;; exit status the execution boundary should return when this aborts a script.
(struct shell-expansion-error exn:fail (status) #:transparent)

(define (raise-expansion-error! msg [status 2])
  (raise (shell-expansion-error msg (current-continuation-marks) status)))

(define (wildcard-char? ch)
  (and (memv ch '(#\* #\? #\[)) #t))

;; fields : reversed list of emitted fields (text cells glob?)
;; cells  : reversed list of (char . active?) cells for the current field
;; ws-flushed? : an IFS whitespace delimiter just finalized a field (so an
;;               adjacent non-whitespace delimiter merges with it)
;; skip-ws?    : ignore immediately following IFS whitespace (after a
;;               non-whitespace delimiter)
(struct exp-state (fields cells started? glob? ws-flushed? skip-ws?) #:transparent)

(define (mark-started st)
  (if (exp-state-started? st)
      st
      (struct-copy exp-state st [started? #t])))

(define (field-cells->text cells)
  (list->string (map car cells)))

(define (push-current-field st)
  (define cells (reverse (exp-state-cells st)))
  (define field (list (field-cells->text cells) cells (exp-state-glob? st)))
  (exp-state (cons field (exp-state-fields st))
             '() #f #f #f #f))

(define (push-empty-field st)
  (exp-state (cons (list "" '() #f) (exp-state-fields st))
             '() #f #f #f #f))

(define (finish-fields st)
  (if (exp-state-started? st)
      (push-current-field st)
      st))

(define (append-char st ch active?)
  (define st* (struct-copy exp-state st
                           [ws-flushed? #f]
                           [skip-ws? #f]))
  (exp-state (exp-state-fields st*)
             (cons (cons ch active?) (exp-state-cells st*))
             #t
             (or (exp-state-glob? st*)
                 (and active? (wildcard-char? ch)))
             #f
             #f))

(define (append-text st text active?)
  (for/fold ([st st]) ([ch (in-string text)])
    (append-char st ch active?)))

(define (append-split st text ifs)
  ;; Field splitting for one expansion chunk using IFS rules:
  ;;  - IFS unset/empty: caller handles empty; nonempty here.
  ;;  - IFS whitespace delimiters are collapsed and leading/trailing ignored.
  ;;  - IFS non-whitespace chars delimit fields, producing empty fields for
  ;;    adjacent/leading delimiters; following IFS whitespace is absorbed.
  (define ifs-chars (string->list ifs))
  (define (in-ifs? ch) (and (memv ch ifs-chars) #t))
  (define (ifs-white? ch)
    (and (memv ch '(#\space #\tab #\newline)) (in-ifs? ch) #t))
  (define (ifs-nonwhite? ch)
    (and (in-ifs? ch) (not (ifs-white? ch)) #t))
  (for/fold ([st st]) ([ch (in-string text)])
    (cond
      [(ifs-white? ch)
       (cond
         [(exp-state-skip-ws? st) st]
         [(exp-state-started? st)
          (define st1 (push-current-field st))
          (struct-copy exp-state st1 [ws-flushed? #t] [skip-ws? #f])]
         [else st])]
      [(ifs-nonwhite? ch)
       (define st1
         (cond
           [(exp-state-started? st) (push-current-field st)]
           [(exp-state-ws-flushed? st) st]
           [else (push-empty-field st)]))
       (struct-copy exp-state st1 [ws-flushed? #f] [skip-ws? #t])]
      [else
       (append-char st ch #t)])))

(define (emit-value st value split? no-split? ifs)
  (cond
    [(and split? (not (string=? ifs "")))
     (append-split st value ifs)]
    [split?
     ;; IFS="" disables splitting; empty unquoted expansion still yields no arg.
     (if (string=? value "")
         st
         (append-text (mark-started st) value #t))]
    [else
     (append-text (mark-started st) value #f)]))

(define (need-null-or-unset? value)
  (or (not value) (string=? value "")))

(define (strip-prefix value pattern longest?)
  (define len (string-length value))
  (define (found k)
    (and (glob-match? pattern (substring value 0 k)) k))
  (cond
    [longest?
     (let loop ([k len])
       (cond
         [(< k 0) value]
         [(found k) => (λ (kk) (substring value kk))]
         [else (loop (sub1 k))]))]
    [else
     (let loop ([k 0])
       (cond
         [(> k len) value]
         [(found k) => (λ (kk) (substring value kk))]
         [else (loop (add1 k))]))]))

(define (strip-suffix value pattern longest?)
  (define len (string-length value))
  (define (found k)
    (and (glob-match? pattern (substring value k len)) k))
  (cond
    ;; shortest suffix -> largest start index; longest suffix -> smallest.
    [longest?
     (let loop ([k 0])
       (cond
         [(> k len) value]
         [(found k) => (λ (kk) (substring value 0 kk))]
         [else (loop (add1 k))]))]
    [else
     (let loop ([k len])
       (cond
         [(< k 0) value]
         [(found k) => (λ (kk) (substring value 0 kk))]
         [else (loop (sub1 k))]))]))

(define (expand-word-token/result wt [status 0] [lookup getenv]
                                  #:cmdsub [cmdsub #f]
                                  #:glob [glob #f]
                                  #:no-split? [no-split? #f]
                                  #:nounset? [nounset? #f]
                                  #:args [args '()]
                                  #:ifs [ifs " \t\n"]
                                  #:zero [zero "magicsh"])
  (define pieces (word-token-pieces wt))
  (define assign-box (box '()))
  (define (record-assign! name value)
    (set-box! assign-box (cons (cons name value) (unbox assign-box))))
  (define (lookup-local name)
    (define hit (assoc name (unbox assign-box)))
    (if hit (cdr hit) (lookup name)))
  (define (positional-index name)
    (and (regexp-match? #px"^[0-9]+$" name)
         (string->number name)))
  (define (ifs-star-separator)
    (if (string=? ifs "")
        ""
        (string (string-ref ifs 0))))
  (define (nounset-fail! name)
    (raise-expansion-error! (format "~a: parameter not set" name) 2))
  (define (param-lookup name)
    (cond
      [(string=? name "?") (number->string status)]
      [(string=? name "#") (number->string (length args))]
      [(string=? name "@")
       (if (null? args) #f (string-join args " "))]
      [(string=? name "*")
       (if (null? args) #f (string-join args (ifs-star-separator)))]
      [(positional-index name)
       => (λ (n)
            (cond
              [(= n 0) zero]
              [(<= n (length args)) (list-ref args (sub1 n))]
              [else #f]))]
      [else (lookup-local name)]))
  (define (expand-word-token-no-split wt)
    (define-values (fields assigns)
      (expand-word-token/result wt status lookup-local
                                #:cmdsub cmdsub
                                #:glob #f
                                #:no-split? #t
                                #:nounset? nounset?
                                #:args args
                                #:ifs ifs
                                #:zero zero))
    (for ([a (in-list assigns)])
      (record-assign! (car a) (cdr a)))
    (if (null? fields) "" (car fields)))
  (define (expand-fragment text)
    ;; Expand a ${...} operator word without field splitting/globbing.
    (expand-word-token-no-split (scan-word-fragment text)))
  (define (parse-signed-integer s)
    (define t (string-trim s))
    (and (regexp-match? #px"^[+-]?[0-9]+$" t)
         (string->number t)))
  (define (operand-text operand)
    (cond
      [(word-token? operand) (expand-word-token-no-split operand)]
      [(string? operand) operand]
      [else ""]))
  (define (expand-param-piece p)
    (define name (param-name p))
    (define op (param-op p))
    (define operand (param-operand p))
    (define val (param-lookup name))
    (define (do-assign! new-value)
      (record-assign! name new-value)
      new-value)
    (define (substring-expand body)
      (define parts (string-split body ":"))
      (define off (parse-signed-integer (car parts)))
      (unless off
        (error 'magicsh "arithmetic in ${~a:...} is not supported (non-goal)" name))
      (define value (or val ""))
      (define chars (string->list value))
      (define n (length chars))
      (define start-index
        (if (< off 0) (max 0 (+ n off)) (min n off)))
      (cond
        [(= (length parts) 1)
         (list->string (drop chars start-index))]
        [(= (length parts) 2)
         (define l (parse-signed-integer (cadr parts)))
         (unless l
           (error 'magicsh "arithmetic in ${~a:...:...} is not supported (non-goal)" name))
         (if (< l 0)
             (list->string (drop chars (max start-index (- n (abs l)))))
             (list->string (take (drop chars start-index)
                                 (min l (- n start-index)))))]
        [else (error 'magicsh "unsupported substring expansion for ${~a}" name)]))
    (cond
      [(eq? op 'ref)
       (when (and nounset? (not val)) (nounset-fail! name))
       (or val "")]
      [(eq? op 'length)
       (when (and nounset? (not val)) (nounset-fail! name))
       (number->string (string-length (or val "")))]
      [(eq? op ':-)
       (if (need-null-or-unset? val) (operand-text operand) (or val ""))]
      [(eq? op '-)
       (if (not val) (operand-text operand) val)]
      [(eq? op ':=)
       (if (need-null-or-unset? val)
           (do-assign! (operand-text operand))
           (or val ""))]
      [(eq? op '=)
       (if (not val)
           (do-assign! (operand-text operand))
           val)]
      [(eq? op ':+)
       (if (need-null-or-unset? val) "" (operand-text operand))]
      [(eq? op '+)
       (if (not val) "" (operand-text operand))]
      [(eq? op ':?)
       (if (need-null-or-unset? val)
           (let ([m (operand-text operand)])
             (raise-expansion-error!
              (format "~a: ~a" name
                      (if (string=? m "") "parameter null or not set" m))
              2))
           val)]
      [(eq? op '?)
       (if (not val)
           (let ([m (operand-text operand)])
             (raise-expansion-error!
              (format "~a: ~a" name
                      (if (string=? m "") "parameter not set" m))
              2))
           val)]
      [(eq? op 'trim-prefix-long)
       (when (and nounset? (not val)) (nounset-fail! name))
       (strip-prefix (or val "") (operand-text operand) #t)]
      [(eq? op 'trim-prefix)
       (when (and nounset? (not val)) (nounset-fail! name))
       (strip-prefix (or val "") (operand-text operand) #f)]
      [(eq? op 'trim-suffix-long)
       (when (and nounset? (not val)) (nounset-fail! name))
       (strip-suffix (or val "") (operand-text operand) #t)]
      [(eq? op 'trim-suffix)
       (when (and nounset? (not val)) (nounset-fail! name))
       (strip-suffix (or val "") (operand-text operand) #f)]
      [(eq? op 'substring)
       (when (and nounset? (not val)) (nounset-fail! name))
       (substring-expand (if (string? operand) operand (operand-text operand)))]
      [else
       (error 'magicsh "unsupported parameter expansion operator: ~s" op)]))
  (define (emit-at st split?)
    (if (null? args)
        st
        (let loop ([st st] [vs args])
          (cond
            [(null? vs) st]
            [else
             (define v (car vs))
             (define st*
               (cond
                 [split? (emit-value st v #t no-split? ifs)]
                 [(string=? v "") (mark-started st)]
                 [else (append-text (mark-started st) v #f)]))
             (if (null? (cdr vs))
                 st*
                 (loop (if (exp-state-started? st*)
                           (push-current-field st*)
                           (push-empty-field st*))
                       (cdr vs)))]))))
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
        (cmdsub (if (cmdsub-program p) (cmdsub-program p) (cmdsub-source p)))
        (error 'expand-word-token
               "command substitution requires a runtime context")))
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
       (define (emit v) (emit-value st v split? no-split? ifs))
       (cond
         [(string=? name "@") (emit-at st split?)]
         [(string=? name "*")
          (emit (if (null? args) "" (string-join args (ifs-star-separator))))]
         [(string=? name "#")
          (emit (number->string (length args)))]
         [(positional-index name)
          => (λ (n)
               (cond
                 [(= n 0) (emit zero)]
                 [(<= n (length args)) (emit (list-ref args (sub1 n)))]
                 [(and nounset? (> n 0)) (nounset-fail! name)]
                 [else (emit "")]))]
         [else
          (define v
            (cond
              [(string=? name "?") (number->string status)]
              [else (lookup-local name)]))
          (when (and nounset? (not v) (not (string=? name "?")))
            (nounset-fail! name))
          (emit (or v ""))])]
      [(param? p)
       (define split? (and (param-split? p) (not no-split?)))
       (emit-value st (expand-param-piece p) split? no-split? ifs)]
      [(cmdsub? p)
       (define split? (and (cmdsub-split? p) (not no-split?)))
       (emit-value st (cmdsub-value p) split? no-split? ifs)]
      [(arith-exp? p)
       (define split? (and (arith-exp-split? p) (not no-split?)))
       (define expanded-source (expand-fragment (arith-exp-source p)))
       (define-values (val overrides)
         (eval-arith expanded-source (λ (name) (param-lookup name))))
       (for ([(name v) (in-hash overrides)])
         (record-assign! name (number->string v)))
       (emit-value st (number->string val) split? no-split? ifs)]
      [else st]))

  (define initial
    (if expand-tilde?
        (append-text (mark-started
                      (exp-state '() '() no-split? #f #f #f))
                     (or (lookup-local "HOME") "") #f)
        (exp-state '() '() no-split? #f #f #f)))
  (define final
    (for/fold ([st initial])
              ([p (in-list (if expand-tilde? (cdr pieces) pieces))])
      (expand-piece st p)))
  (define final*
    (if at-only-no-args? final (finish-fields final)))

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

  (define fields (append* (map field->strings (reverse (exp-state-fields final*)))))
  (values fields (reverse (unbox assign-box))))

(define (expand-word-token wt [status 0] [lookup getenv]
                           #:cmdsub [cmdsub #f]
                           #:glob [glob #f]
                           #:no-split? [no-split? #f]
                           #:nounset? [nounset? #f]
                           #:args [args '()]
                           #:ifs [ifs " \t\n"]
                           #:zero [zero "magicsh"])
  (define-values (fields _assigns)
    (expand-word-token/result wt status lookup
                              #:cmdsub cmdsub
                              #:glob glob
                              #:no-split? no-split?
                              #:nounset? nounset?
                              #:args args
                              #:ifs ifs
                              #:zero zero))
  fields)
