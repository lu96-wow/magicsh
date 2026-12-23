#lang racket

;;; rebuild/magicsh/posix/builtins/read.rkt
;;;
;;; POSIX `read [-r] [VAR...]` with IO-level shared line buffering, backslash
;;; continuation, and IFS-aware field splitting.

(require racket/list
         racket/string
         "../../env/config.rkt"
         "../../exec/context.rkt"
         "../../exec/assign.rkt"
         "../../exec/expand.rkt"
         "../../exec/io.rkt"
         "../common.rkt")

(provide builtin-read)

(define (read-escape-cells line)
  (let loop ([cs (string->list line)] [acc '()])
    (cond
      [(null? cs) (values (reverse acc) #f)]
      [(char=? (car cs) #\\)
       (cond
         [(null? (cdr cs)) (values (reverse acc) #t)]
         [else (loop (cddr cs) (cons (cons (cadr cs) #t) acc))])]
      [else (loop (cdr cs) (cons (cons (car cs) #f) acc))])))

(define (read-line-cells ctx raw?)
  (let loop ([seen? #f] [acc '()])
    (define line (io-read-line (sh-ctx-io ctx)))
    (cond
      [(eof-object? line)
       (if seen? acc #f)]
      [else
       (define-values (cells cont?)
         (if raw?
             (values (for/list ([ch (in-string line)]) (cons ch #f)) #f)
             (read-escape-cells line)))
       (define acc* (append acc cells))
       (if cont?
           (loop #t acc*)
           acc*)])))

(define (read-cells->string cells)
  (list->string (map car cells)))

(define (read-ifs-delim? cell ifs-chars)
  (and (not (cdr cell)) (memv (car cell) ifs-chars) #t))

(define (read-ifs-white? cell ifs-chars)
  (and (not (cdr cell))
       (let ([ch (car cell)])
         (and (memv ch '(#\space #\tab #\newline))
              (memv ch ifs-chars) #t))))

(define (read-ifs-nonwhite-delim? cell ifs-chars)
  (and (read-ifs-delim? cell ifs-chars)
       (not (read-ifs-white? cell ifs-chars))))

(define (read-drop-leading-ifs-ws cs ifs-chars)
  (let loop ([cs cs])
    (if (and (pair? cs) (read-ifs-white? (car cs) ifs-chars))
        (loop (cdr cs))
        cs)))

(define (read-trim-trailing-ifs-ws cs ifs-chars)
  (reverse (read-drop-leading-ifs-ws (reverse cs) ifs-chars)))

(define (read-drop-ifs-delims cs ifs-chars)
  (define a (read-drop-leading-ifs-ws cs ifs-chars))
  (if (and (pair? a) (read-ifs-nonwhite-delim? (car a) ifs-chars))
      (read-drop-leading-ifs-ws (cdr a) ifs-chars)
      a))

(define (read-take-field cs ifs-chars)
  (let loop ([cs cs] [acc '()])
    (cond
      [(null? cs) (values (reverse acc) '() #f)]
      [(read-ifs-delim? (car cs) ifs-chars)
       (values (reverse acc) (cdr cs) #t)]
      [else (loop (cdr cs) (cons (car cs) acc))])))

(define (split-read-fields cells ifs n)
  ;; Returns n strings following POSIX read field-splitting rules.
  (define ifs-chars (string->list ifs))
  (cond
    [(string=? ifs "")
     (append (list (read-cells->string cells))
             (make-list (sub1 n) ""))]
    [(= n 1)
     (list (read-cells->string
            (read-trim-trailing-ifs-ws
             (read-drop-leading-ifs-ws cells ifs-chars)
             ifs-chars)))]
    [else
     (let loop ([cs cells] [i 0] [acc '()])
       (cond
         [(= i (sub1 n))
          (define rest
            (read-cells->string
             (read-trim-trailing-ifs-ws
              (read-drop-leading-ifs-ws cs ifs-chars)
              ifs-chars)))
          (reverse (cons rest acc))]
         [else
          (define cs1 (read-drop-leading-ifs-ws cs ifs-chars))
          (cond
            [(null? cs1)
             (reverse (append (make-list (- n i) "") acc))]
            [(read-ifs-nonwhite-delim? (car cs1) ifs-chars)
             (loop (read-drop-leading-ifs-ws (cdr cs1) ifs-chars)
                   (add1 i)
                   (cons "" acc))]
            [else
             (define-values (field rest had-delim?)
               (read-take-field cs1 ifs-chars))
             (define next (if had-delim?
                              (read-drop-ifs-delims rest ifs-chars)
                              rest))
             (loop next (add1 i)
                   (cons (read-cells->string field) acc))])]))]))

(define (builtin-read argv ctx)
  (let loop ([rest argv] [raw? #f])
    (cond
      [(null? rest) (apply-read '() raw? ctx)]
      [(string=? (car rest) "--") (apply-read (cdr rest) raw? ctx)]
      [(and (> (string-length (car rest)) 1)
            (char=? (string-ref (car rest) 0) #\-))
       (define chars (string->list (substring (car rest) 1)))
       (cond
         [(andmap (λ (c) (char=? c #\r)) chars)
          (loop (cdr rest) #t)]
         [else
          (write-err ctx (format "read: invalid option: ~a\n" (car rest)))
          (values ctx 2)])]
      [else (apply-read rest raw? ctx)])))

(define (apply-read vars raw? ctx)
  (define var-names
    (if (null? vars) (list "REPLY") vars))
  (define bad (for/first ([v (in-list var-names)]
                          #:unless (regexp-match? name-only-rx v))
                v))
  (cond
    [bad
     (write-err ctx (format "read: invalid variable name: ~a\n" bad))
     (values ctx 2)]
    [else
     (define cells (read-line-cells ctx raw?))
     (cond
       [(not cells) (values ctx 1)]
       [else
        (define ifs (ctx-ifs ctx))
        (define values* (split-read-fields cells ifs (length var-names)))
        (with-handlers
            ([readonly-error?
              (λ (e)
                (write-err ctx (readonly-error-message e "read"))
                (values ctx 1))])
          (define rt (sh-ctx-runtime ctx))
          (define cfg
            (for/fold ([cfg (sh-ctx-config ctx)])
                      ([name (in-list var-names)]
                       [val (in-list values*)])
              (assign-var cfg rt name val)))
          (values (sh-ctx-with-config ctx cfg) 0))])]))
