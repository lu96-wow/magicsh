#lang racket

;;; magicsh - shell syntax AST and parse errors

(provide
 (struct-out word-token) (struct-out lit) (struct-out var)
 (struct-out redir) (struct-out simple-command)
 (struct-out direct-command)
 (struct-out pipeline) (struct-out command-line)
 (struct-out token)
 shell-incomplete? shell-incomplete-message
 incomplete! parse-error)

(struct word-token (pieces) #:transparent)
(struct lit (text quoted?) #:transparent)
(struct var (name split?) #:transparent)

;; redir: kind = 'in | 'out | 'append | 'dup
(struct redir (kind fd target) #:transparent)
(struct simple-command (words redirs) #:transparent)
;; Lowered direct command invocation from s-exp command lambdas:
;; handler #f + program string => external; handler procedure => in-process builtin.
(struct direct-command (name args handler program redirs) #:transparent)
(struct pipeline (commands) #:transparent)
;; items: list of (cons connector pipeline), connector = 'start | 'and | 'or
;; background? : #t when the command line ends with '&'
(struct command-line (items background?) #:transparent)

(struct shell-incomplete exn:fail () #:transparent)
(define (shell-incomplete-message e) (exn-message e))

(struct token (kind value) #:transparent)

(define (incomplete! msg)
  (raise (shell-incomplete msg (current-continuation-marks))))

(define (parse-error msg)
  (error 'shell-parse "~a" msg))
