#lang racket

;;; rebuild/magicsh/ast/model.rkt - shell surface syntax AST and parse errors
;;;
;;; This is parsed shell syntax only.  It is consumed by exec/transform.rkt,
;;; which lowers control flow/functions into first-class computations; these
;;; structs are not runtime execution nodes.

(provide
 (struct-out word-token) (struct-out lit) (struct-out var) (struct-out cmdsub)
 (struct-out param)
 (struct-out heredoc-body)
 (struct-out arith-exp)
 (struct-out arith-command)
 (struct-out arith-for-command)
 (struct-out redir) (struct-out simple-command)
 (struct-out direct-command)
 (struct-out compound-command)
 (struct-out if-command)
 (struct-out for-command)
 (struct-out while-command)
 (struct-out function-def)
 (struct-out case-command)
 (struct-out pipeline) (struct-out command-line)
 (struct-out token)
 shell-incomplete? shell-incomplete-message
 raise-incomplete! parse-error)

(struct word-token (pieces) #:transparent)
(struct lit (text quoted?) #:transparent)
(struct var (name split?) #:transparent)
;; Command substitution: source text plus parsed nested program IR.
;; program is #f only on freshly lexed/runtime fragments until normalized.
(struct cmdsub (source program split?) #:transparent)
;; Structured parameter expansion: name, operator symbol, operand word/string
(struct param (name op operand split?) #:transparent)
;; Attached here-document body: structured word parts + expansion metadata.
(struct heredoc-body (parts expand? strip?) #:transparent)
;; Arithmetic expansion $((...)) / $[...]
(struct arith-exp (source split?) #:transparent)
;; Arithmetic command ((...)) with optional redirections
(struct arith-command (source negated? redirs) #:transparent)
;; for ((init; cond; update)) do ... done
(struct arith-for-command (init cond update body redirs negated?) #:transparent)

;; redir: kind = 'in | 'inout | 'out | 'clobber | 'append | 'dup | 'heredoc | 'herestring
(struct redir (kind fd target) #:transparent)
;; assignments: list of (cons name value-word-token) before the command word
;; negated? : leading shell '!' prefixes toggled by parity
(struct simple-command (words redirs assignments negated?) #:transparent)
;; Lowered direct command invocation from s-exp command lambdas:
;; handler #f + program string => external; handler procedure => in-process builtin.
(struct direct-command (name args handler program redirs) #:transparent)
;; Surface compound command: kind = 'group (current state) | 'subshell
;; (isolated state); lines are command-lines inside { }, [ ], or ( ).
(struct compound-command (kind lines redirs negated?) #:transparent)
;; branches: list of (cons condition-lines body-lines); else-lines is #f or list
(struct if-command (branches else-lines redirs negated?) #:transparent)
;; words: 'default (iterate positional params) or list of word-token
(struct for-command (var words body redirs negated?) #:transparent)
;; kind = 'while | 'until
(struct while-command (kind condition body redirs negated?) #:transparent)
;; Shell function definition: name and body command AST.
(struct function-def (name body) #:transparent)
;; clauses: list of (cons patterns body) for `case WORD in ... esac`
(struct case-command (word clauses redirs negated?) #:transparent)
;; stderr-pipes: one boolean per connector between stages (#t for |&)
(struct pipeline (commands stderr-pipes) #:transparent)
;; items: list of (cons connector pipeline), connector = 'start | 'and | 'or
;; background? : #t when the command line ends with '&'
(struct command-line (items background?) #:transparent)

(struct shell-incomplete exn:fail () #:transparent)
(define (shell-incomplete-message e) (exn-message e))

(struct token (kind value) #:transparent)

(define (raise-incomplete! msg)
  (raise (shell-incomplete msg (current-continuation-marks))))

(define (parse-error msg)
  (error 'shell-parse "~a" msg))
