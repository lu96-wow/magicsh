#lang racket

;;; magicsh - command protocol, invocations, and command tables
;;;
;;; A command binding is a callable value (procedure, or struct with
;;; prop:procedure) that accepts string arguments and returns a
;;; command-invocation describing the concrete execution:
;;;   * builtin: handler lambda (args shell-state io) -> (values state status)
;;;   * external: explicit external program name (spawned via os/linux/process.rkt)
;;;
;;; Command tables map command names to command bindings; both shell syntax and
;;; s-exp command specs resolve through the same table.

(require "io.rkt")

(provide
 ;; command protocol / records
 (struct-out command)
 (struct-out external-command)
 (struct-out command-invocation)
 command-invocation? command-invocation-name command-invocation-args
 command-invocation-handler command-invocation-program
 command-invocation-builtin?
 make-command make-external-command
 command-entry? command-entry-name
 ;; command tables
 command-table? make-command-table commands+ command-table-ref
 command-table-names command-table-commands
 command-lambda)

;; ── command values / invocations ──────────────────────────────────────

(define (arg->string a)
  (cond
    [(string? a) a]
    [(number? a) (number->string a)]
    [(char? a) (string a)]
    [else (format "~a" a)]))

;; handler: procedure (args state io) -> (values state status)
;; program: #f for builtin invocation; executable name/path for external
(struct command-invocation (name args handler program) #:transparent)

(define (command-invocation-builtin? inv)
  (and (command-invocation? inv) (procedure? (command-invocation-handler inv))))

;; Callable command value: (pwd) / (echo "hi") => command-invocation
(struct command (name handler description)
  #:transparent
  #:property prop:procedure
  (lambda (self . args)
    (command-invocation (command-name self)
                        (map arg->string args)
                        (command-handler self)
                        #f)))

;; Explicit external command value, e.g. (define ls (make-external-command "ls" "ls"))
;; Calling (ls "-l") returns an external invocation; it never re-enters command
;; lookup for its program name, so it cannot recurse.
(struct external-command (name program)
  #:transparent
  #:property prop:procedure
  (lambda (self . args)
    (command-invocation (external-command-name self)
                        (map arg->string args)
                        #f
                        (external-command-program self))))

(define (command-entry? x)
  (or (command? x) (external-command? x)))

(define (command-entry-name x)
  (cond
    [(command? x) (command-name x)]
    [(external-command? x) (external-command-name x)]
    [else (error 'command-entry-name "not a command entry: ~a" x)]))

(define (make-command name handler [description ""])
  (unless (string? name)
    (error 'make-command "command name must be a string"))
  (unless (procedure? handler)
    (error 'make-command "command handler must be a procedure"))
  (command name handler description))

(define (make-external-command name program)
  (unless (string? name)
    (error 'make-external-command "command name must be a string"))
  (unless (string? program)
    (error 'make-external-command "program must be a string"))
  (external-command name program))

;; ── command tables ────────────────────────────────────────────────────

(struct command-table (entries) #:transparent)

(define (make-command-table commands)
  (command-table
   (for/fold ([table (hash)]) ([cmd (in-list commands)])
     (unless (command-entry? cmd)
       (error 'make-command-table "expected command, got: ~a" cmd))
     (hash-set table (command-entry-name cmd) cmd))))

(define (commands+ . tables)
  (command-table
   (for/fold ([table (hash)]) ([t (in-list tables)])
     (unless (command-table? t)
       (error 'commands+ "expected command-table, got: ~a" t))
     (for/fold ([acc table])
               ([(name cmd) (in-hash (command-table-entries t))])
       (hash-set acc name cmd)))))

(define (command-table-ref table name)
  (hash-ref (command-table-entries table) name #f))

(define (command-table-names table)
  (sort (hash-keys (command-table-entries table)) string<?))

(define (command-table-commands table)
  (hash-values (command-table-entries table)))

(define (command-lambda name f [description ""])
  (unless (procedure? f)
    (error 'command-lambda "expected procedure"))
  (make-command
   name
   (λ (args st io)
     (define in (io-input-lambda io))
     (define out (io-output-lambda io))
     (define err (λ (v) (io-write-err io v)))
     (define status
       (cond
         [(procedure-arity-includes? f 4) (f args in out err)]
         [(procedure-arity-includes? f 3) (f args in out)]
         [else (error 'command-lambda
                      "handler must accept (args in out) or (args in out err)")]))
     (unless (exact-integer? status)
       (error 'command-lambda "handler must return integer status, got: ~a" status))
     (values st status))
   description))
