#lang racket

;;; magicsh/env/arg-spec.rkt - declarative command argument binding
;;;
;;; sh-def parameter declarations are serializable data.  A declaration is
;;; either a bare symbol (required positional string, the original shorthand)
;;; or a typed parameter descriptor:
;;;
;;;   (name type kwarg ...)
;;;
;;; Typed descriptors are options by default: they match position-independent
;;; (option, value) pairs from argv.  Leading '-' / '--' on option tokens and
;;; aliases is optional and ignored for matching; the core identity is the
;;; canonical alias name.  Use #:positional? #t for a typed positional arg.
;;;
;;; Supported types:
;;;   string | integer | number | boolean | flag | path
;;;   (enum sym ...) | (list T) | (maybe T)
;;;
;;; Supported keywords:
;;;   #:aliases LIST | #:short ALIAS | #:long ALIAS | #:option ALIAS
;;;   #:required? BOOL | #:default VALUE | #:positional? BOOL | #:repeat? BOOL
;;;
;;; Parsing/binding is pure:
;;;   (parse-param-specs params) -> (listof arg-spec)
;;;   (bind-argv specs argv)     -> (values bound-values error-or-#f)
;;;
;;; argv tokens are consumed in pairs for value-taking options:
;;;   -a 10, a 10, --alpha 10, --alpha=10, -a=10
;;; A leading '--' ends option parsing; the rest are positional.
;;; If an option alias is omitted, the parameter name is the alias.

(require racket/list
         racket/string)

(provide
 (struct-out arg-spec)
 param-decl?
 param-decl-name
 param-decl-display
 parse-param-specs
 bind-argv)

(struct arg-spec
  (name       ; symbol
   type       ; parsed type datum
   positional? ; boolean: #t => binds from positional tokens
   aliases    ; listof string: option aliases as declared
   required?  ; boolean
   default    ; any (used when absent and not required)
   repeat?    ; boolean: collect repeated option values into a list
   arity)     ; 0 for flag, 1 for value-taking params
  #:transparent)

(define primitive-types '(string integer number boolean flag path))

(define (param-decl? v)
  (or (symbol? v)
      (and (pair? v) (symbol? (car v)))))

(define (param-decl-name decl)
  (cond
    [(symbol? decl) decl]
    [(and (pair? decl) (symbol? (car decl))) (car decl)]
    [else
     (error 'param-decl-name "invalid parameter declaration: ~s" decl)]))

(define (param-decl-display decl)
  (cond
    [(symbol? decl) (symbol->string decl)]
    [(and (pair? decl) (symbol? (car decl)))
     (if (pair? (cdr decl))
         (format "~a:~a" (car decl) (cadr decl))
         (symbol->string (car decl)))]
    [else (format "~s" decl)]))

(define (unwrap-quote v)
  (if (and (pair? v)
           (eq? (car v) 'quote)
           (= (length v) 2))
      (cadr v)
      v))

(define (validate-type who type)
  (define (valid? t)
    (cond
      [(symbol? t) (and (memq t primitive-types) #t)]
      [(pair? t)
       (case (car t)
         [(list maybe)
          (and (= (length t) 2)
               (not (eq? (cadr t) 'flag))
               (valid? (cadr t)))]
         [(enum)
          (and (pair? (cdr t)) (andmap symbol? (cdr t)))]
         [else #f])]
      [else #f]))
  (unless (valid? type)
    (error who "invalid parameter type: ~s" type))
  type)

(define (type-display type)
  (cond
    [(symbol? type) (symbol->string type)]
    [(and (pair? type) (eq? (car type) 'enum))
     (format "one of (~a)"
             (string-join (map symbol->string (cdr type)) " "))]
    [(and (pair? type) (memq (car type) '(list maybe)))
     (format "~a of ~a" (car type) (type-display (cadr type)))]
    [else (format "~s" type)]))

(define (unwrap-aliases v who)
  (define u (unwrap-quote v))
  (define items
    (cond
      [(string? u) (list u)]
      [(symbol? u) (list (symbol->string u))]
      [(list? u) u]
      [else (error who "aliases must be a string or list of strings: ~s" v)]))
  (for/list ([a (in-list items)])
    (cond
      [(string? a) a]
      [(symbol? a) (symbol->string a)]
      [else (error who "alias must be a string or symbol: ~s" a)])))

(define (keyword-pairs who kvs)
  (unless (even? (length kvs))
    (error who "keyword arguments must be key/value pairs: ~s" kvs))
  (let loop ([xs kvs] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [else
       (define k (car xs))
       (define v (cadr xs))
       (unless (keyword? k)
         (error who "expected keyword in parameter declaration, got: ~s" k))
       (loop (cddr xs) (cons (cons k v) acc))])))

(define (kw-ref kvs key default)
  (define p (assoc key kvs))
  (if p (values (cdr p) #t) (values default #f)))

(define (canonical-option-key s)
  (unless (string? s)
    (error 'canonical-option-key "expected string, got: ~s" s))
  (define n (string-length s))
  (define i
    (let loop ([i 0])
      (if (and (< i n) (char=? (string-ref s i) #\-))
          (loop (add1 i))
          i)))
  (define stripped (substring s i))
  (when (string=? stripped "")
    (error 'parse-param-specs "empty option alias: ~s" s))
  stripped)

(define (bool-value who kw v)
  (define u (unwrap-quote v))
  (unless (boolean? u)
    (error who "~a expects a boolean, got: ~s" kw v))
  u)

(define (scalar-default-matches? type v)
  (cond
    [(eq? type 'string) (string? v)]
    [(eq? type 'path) (or (string? v) (path? v))]
    [(eq? type 'integer) (exact-integer? v)]
    [(eq? type 'number) (number? v)]
    [(eq? type 'boolean) (boolean? v)]
    [(eq? type 'flag) (boolean? v)]
    [(and (pair? type) (eq? (car type) 'enum))
     (and (symbol? v) (memq v (cdr type)) #t)]
    [(and (pair? type) (eq? (car type) 'maybe))
     (or (not v) (scalar-default-matches? (cadr type) v))]
    [else #f]))

(define (validate-default-value who name type v repeat?)
  (define (element-type-of t)
    (if (and (pair? t) (eq? (car t) 'list)) (cadr t) t))
  (define ok?
    (cond
      [(and (or repeat?
                (and (pair? type) (eq? (car type) 'list)))
            (list? v))
       (andmap (lambda (x) (scalar-default-matches? (element-type-of type) x)) v)]
      [(and (pair? type) (eq? (car type) 'list)) #f]
      [else (scalar-default-matches? type v)]))
  (unless ok?
    (error who "default for ~a does not match declared type ~s: ~s"
           name type v))
  v)

(define (normalize-default-value type v)
  (cond
    [(eq? type 'path) (if (path? v) v (string->path v))]
    [(and (pair? type) (eq? (car type) 'enum))
     (if (string? v) (string->symbol v) v)]
    [(and (pair? type) (eq? (car type) 'list))
     (map (lambda (x) (normalize-default-value (cadr type) x)) v)]
    [(and (pair? type) (eq? (car type) 'maybe))
     (if v (normalize-default-value (cadr type) v) #f)]
    [else v]))

(define (parse-param-decl decl)
  (cond
    [(symbol? decl)
     ;; Original positional-string shorthand: required positional argument.
     (arg-spec decl 'string #t '() #t #f #f 1)]
    [(and (pair? decl) (symbol? (car decl)) (pair? (cdr decl)))
     (define name (car decl))
     (define type (validate-type 'parse-param-specs (cadr decl)))
     (define kvs (keyword-pairs 'parse-param-specs (cddr decl)))
     (define allowed
       '(#:aliases #:short #:long #:option
         #:required? #:default #:positional? #:repeat?))
     (for ([p (in-list kvs)])
       (unless (memq (car p) allowed)
         (error 'parse-param-specs "unknown parameter keyword: ~a" (car p))))
     (define-values (pos-raw pos-kw?) (kw-ref kvs '#:positional? #f))
     (define positional? (and pos-kw? (bool-value 'parse-param-specs
                                                   '#:positional?
                                                   pos-raw)))
     (define arity
       (if (eq? type 'flag) 0 1))
     (when (and positional? (= arity 0))
       (error 'parse-param-specs
              "flag parameter cannot be positional: ~s" name))
     ;; Aliases: #:aliases may provide a list; #:short/#:long/#:option each
     ;; provide one alias (or a list, which we accept as well).
     (define alias-groups
       (for/list ([p (in-list kvs)]
                  #:when (memq (car p) '(#:aliases #:short #:long #:option)))
         (unwrap-aliases (cdr p) 'parse-param-specs)))
     (define aliases
       (cond
         [positional?
          (when (pair? alias-groups)
            (error 'parse-param-specs
                   "positional parameter cannot declare option aliases: ~s"
                   name))
          '()]
         [(pair? alias-groups) (append* alias-groups)]
         [else (list (symbol->string name))]))
     (when (and (not positional?) (null? aliases))
       (error 'parse-param-specs "option parameter needs at least one alias: ~s"
              name))
     ;; required? / repeat? / default
     (define-values (req-raw req-kw?) (kw-ref kvs '#:required? #f))
     (define list-type? (and (pair? type) (eq? (car type) 'list)))
     (define-values (rep-raw rep-kw?) (kw-ref kvs '#:repeat? #f))
     (define repeat?
       (if rep-kw?
           (bool-value 'parse-param-specs '#:repeat? rep-raw)
           (and list-type? #t)))
     (define-values (def-val def-kw?) (kw-ref kvs '#:default #f))
     ;; Options are optional by default.  Positional args are required by
     ;; default, but an explicit #:default makes them optional unless the
     ;; caller also says #:required? #t.
     (define required?
       (if req-kw?
           (bool-value 'parse-param-specs '#:required? req-raw)
           (and positional? (not def-kw?))))
     (define default
       (cond
         [def-kw?
          (define raw (unwrap-quote def-val))
          (validate-default-value 'parse-param-specs name type raw repeat?)
          (normalize-default-value type raw)]
         [(eq? type 'flag) #f]
         [(or list-type? repeat?) '()]
         [else #f]))
     (arg-spec name type positional? aliases required? default repeat? arity)]
    [else
     (error 'parse-param-specs "invalid parameter declaration: ~s" decl)]))

(define (parse-param-specs decls)
  (unless (and (list? decls) (andmap param-decl? decls))
    (error 'parse-param-specs "params must be declarations: ~s" decls))
  (define specs (map parse-param-decl decls))
  ;; duplicate parameter names
  (define seen-names (make-hasheq))
  (for ([s (in-list specs)])
    (when (hash-ref seen-names (arg-spec-name s) #f)
      (error 'parse-param-specs "duplicate parameter name: ~a"
             (arg-spec-name s)))
    (hash-set! seen-names (arg-spec-name s) #t))
  ;; option alias conflicts (after stripping optional leading dashes)
  (define seen-aliases (make-hash))
  (for ([s (in-list specs)]
        #:unless (arg-spec-positional? s))
    (for ([a (in-list (arg-spec-aliases s))])
      (define key (canonical-option-key a))
      (define prev (hash-ref seen-aliases key #f))
      (when (and prev (not (eq? prev s)))
        (error 'parse-param-specs
               "option alias conflict: ~a (~a and ~a)"
               a (arg-spec-name prev) (arg-spec-name s)))
      (hash-set! seen-aliases key s)))
  specs)

(define (raise-bind-error fmt . args)
  (raise (exn:fail (apply format fmt args) (current-continuation-marks))))

(define (coerce-token label type token)
  (define (bad expected)
    (raise-bind-error "~a: expected ~a, got ~s" label expected token))
  (cond
    [(eq? type 'string) token]
    [(eq? type 'path) (string->path token)]
    [(eq? type 'integer)
     (define n (string->number token))
     (if (exact-integer? n) n (bad "integer"))]
    [(eq? type 'number)
     (define n (string->number token))
     (if (number? n) n (bad "number"))]
    [(eq? type 'boolean)
     (define low (string-downcase token))
     (cond
       [(member low '("true" "1" "yes" "on")) #t]
       [(member low '("false" "0" "no" "off")) #f]
       [else (bad "boolean (true/false)")])]
    [(and (pair? type) (eq? (car type) 'enum))
     (define choices (cdr type))
     (define found (for/first ([s (in-list choices)]
                               #:when (string=? (symbol->string s) token))
                     s))
     (if found found (bad (type-display type)))]
    [(and (pair? type) (eq? (car type) 'maybe))
     (coerce-token label (cadr type) token)]
    [else (bad (type-display type))]))

(define (split-inline-equals tok)
  (define idx
    (for/first ([i (in-range (string-length tok))]
                #:when (char=? (string-ref tok i) #\=))
      i))
  (cond
    [idx (values (substring tok 0 idx)
                 (substring tok (add1 idx))
                 #t)]
    [else (values tok "" #f)]))

(define (strip-leading-dashes s)
  (define n (string-length s))
  (define i
    (let loop ([i 0])
      (if (and (< i n) (char=? (string-ref s i) #\-))
          (loop (add1 i))
          i)))
  (substring s i))

(define (looks-like-option-token? tok)
  (and (positive? (string-length tok))
       (char=? (string-ref tok 0) #\-)
       (not (string=? tok "-"))))

(define (element-type spec)
  (define type (arg-spec-type spec))
  (if (and (pair? type) (eq? (car type) 'list))
      (cadr type)
      type))

;; Bind argv strings to typed values in declaration order.
;; Returns (values values-list error-message-or-#f).
(define (bind-argv specs argv)
  (unless (and (list? specs) (andmap arg-spec? specs))
    (error 'bind-argv "expected parsed arg specs, got: ~s" specs))
  (unless (and (list? argv) (andmap string? argv))
    (error 'bind-argv "expected argv string list, got: ~s" argv))
  (with-handlers
      ([exn:fail? (λ (e) (values '() (exn-message e)))])
    (values (bind-argv! specs argv) #f)))

(define (bind-argv! specs argv)
  (define option-specs
    (filter (λ (s) (not (arg-spec-positional? s))) specs))
  (define alias-table
    (for*/hash ([s (in-list option-specs)]
                [a (in-list (arg-spec-aliases s))])
      (values (canonical-option-key a) s)))
  (define-values (occ-acc pos-acc)
    (let loop ([tokens argv]
               [ended? #f]
               [occ (hash)]
               [pos '()])
      (cond
        [(null? tokens) (values occ (reverse pos))]
        [else
         (define tok (car tokens))
         (cond
           [(and (not ended?) (string=? tok "--"))
            (loop (cdr tokens) #t occ pos)]
           [ended?
            (loop (cdr tokens) #t occ (cons tok pos))]
           [else
            (define-values (lhs inline has-inline?) (split-inline-equals tok))
            (define key (strip-leading-dashes lhs))
            (define spec (hash-ref alias-table key #f))
            (cond
              [spec
               (define name (arg-spec-name spec))
               (cond
                 [(= (arg-spec-arity spec) 0)
                  ;; flag: optional inline boolean value, else #t
                  (define v
                    (if has-inline?
                        (coerce-token (format "option ~a" name)
                                      'boolean inline)
                        #t))
                  (loop (cdr tokens) #f
                        (hash-update occ name (λ (old) (cons v old)) '())
                        pos)]
                 [else
                  (define-values (val-token rest)
                    (if has-inline?
                        (values inline (cdr tokens))
                        (if (null? (cdr tokens))
                            (raise-bind-error "option ~a requires a value" tok)
                            (values (cadr tokens) (cddr tokens)))))
                  (define v
                    (coerce-token (format "argument ~a" name)
                                  (element-type spec)
                                  val-token))
                  (loop rest #f
                        (hash-update occ name (λ (old) (cons v old)) '())
                        pos)])]
              [(looks-like-option-token? tok)
               (raise-bind-error "unknown option: ~a" tok)]
              [else
               (loop (cdr tokens) #f occ (cons tok pos))])])])))

  (define-values (values-rev pos-rest)
    (for/fold ([acc '()] [remaining pos-acc])
              ([s (in-list specs)])
      (cond
        [(arg-spec-positional? s)
         (cond
           [(pair? remaining)
            (define v (coerce-token
                       (format "argument ~a" (arg-spec-name s))
                       (arg-spec-type s)
                       (car remaining)))
            (values (cons v acc) (cdr remaining))]
           [(arg-spec-required? s)
            (raise-bind-error "missing required argument: ~a"
                              (arg-spec-name s))]
           [else
            (values (cons (arg-spec-default s) acc) remaining)])]
        [else
         (define name (arg-spec-name s))
         (define occs (reverse (hash-ref occ-acc name '())))
         (define v
           (cond
             [(null? occs)
              (if (arg-spec-required? s)
                  (raise-bind-error "missing required option: ~a"
                                    (arg-spec-name s))
                  (arg-spec-default s))]
             [(arg-spec-repeat? s) occs]
             [else (last occs)]))
         (values (cons v acc) remaining)])))
  (when (pair? pos-rest)
    (raise-bind-error "unexpected argument: ~a" (car pos-rest)))
  (reverse values-rev))
