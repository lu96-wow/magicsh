#lang racket

;;; rebuild/magicsh/posix/alias-expand.rkt
;;;
;;; Runtime first-word alias expansion for simple commands.  Alias values are
;;; parsed with the shell parser; values that are not a single plain simple
;;; command (e.g. containing pipelines/operators) are intentionally left
;;; unexpanded (full lexical alias expansion is a documented non-goal).

(require racket/list
         racket/string
         "../ast/model.rkt"
         "../syntax/parser.rkt"
         "../env/runtime.rkt"
         "alias.rkt"
         "../exec/context.rkt")

(provide expand-command-aliases)

(define (unquoted-literal-name wt)
  (define ps (word-token-pieces wt))
  (and (pair? ps)
       (andmap (λ (p)
                 (and (lit? p)
                      (not (lit-quoted? p))
                      (positive? (string-length (lit-text p)))))
               ps)
       (apply string-append (map lit-text ps))))

(define (parse-alias-words text)
  (with-handlers ([exn? (λ (_e) #f)])
    (define lines (parse-shell text))
    (cond
      [(null? lines) '()]
      [(not (= (length lines) 1)) #f]
      [else
       (define cl (car lines))
       (define items (command-line-items cl))
       (define plain-line?
         (and (not (command-line-background? cl))
              (= (length items) 1)
              (eq? (caar items) 'start)))
       (if (not plain-line?)
           #f
           (let* ([pl (cdar items)]
                  [cmds (pipeline-commands pl)])
             (if (not (= (length cmds) 1))
                 #f
                 (let ([cmd (car cmds)])
                   (if (and (simple-command? cmd)
                            (not (simple-command-negated? cmd))
                            (null? (simple-command-redirs cmd))
                            (null? (simple-command-assignments cmd)))
                       (simple-command-words cmd)
                       #f)))))])))

(define (expand-command-aliases words ctx)
  (define rt (sh-ctx-runtime ctx))
  (let loop ([ws words] [active '()])
    (cond
      [(null? ws) (values ws ctx)]
      [else
       (define name (unquoted-literal-name (car ws)))
       (define value
         (and name
              (not (member name active))
              (runtime-env-alias-ref rt name)))
       (define alias-words (and value (parse-alias-words value)))
       (cond
         [alias-words
          (loop (append alias-words (cdr ws)) (cons name active))]
         [else (values ws ctx)])])))
