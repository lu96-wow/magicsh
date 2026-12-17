#lang racket

;;; magicsh - shell word expansion and field splitting

(require racket/string
         "ast.rkt")

(provide expand-word-token)

(define (expand-word-token wt [status 0] [lookup getenv])
  (define fields '())      ; reversed list of completed fields
  (define cur "")
  (define started? #f)
  (define (finish-field!)
    (when started?
      (set! fields (cons cur fields))
      (set! cur "")
      (set! started? #f)))
  (define (append-str! s)
    (set! cur (string-append cur s))
    (set! started? #t))
  (for ([p (in-list (word-token-pieces wt))])
    (cond
      [(lit? p)
       (define txt (lit-text p))
       (if (lit-quoted? p)
           (begin (set! started? #t)
                  (set! cur (string-append cur txt)))
           (when (> (string-length txt) 0) (append-str! txt)))]
      [(var? p)
       (define name (var-name p))
       (define val
         (cond
           [(string=? name "?") (number->string status)]
           [else (lookup name)]))
       (define v (or val ""))
       (if (var-split? p)
           (for ([ch (in-string v)])
             (if (memv ch '(#\space #\tab #\newline #\return))
                 (finish-field!)
                 (append-str! (string ch))))
           (set! cur (string-append cur v)))]))
  (finish-field!)
  (reverse fields))
