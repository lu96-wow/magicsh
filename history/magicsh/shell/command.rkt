#lang racket

;;; magicsh - command protocol, invocations, and command tables
;;;
;;; A command binding is a callable value (procedure, or struct with
;;; prop:procedure) that accepts string arguments and returns a
;;; command-invocation describing the concrete execution:
;;;   * builtin: handler lambda (args shell-state io) -> (values state status)
;;;   * external: explicit external program name (spawned via os/linux/process.rkt)
;;;
;;; Command tables map command names to command bindings.  A mutable
;;; command-registry is the session-level environment; command-table values
;;; remain useful for immutable composition/overlays.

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
 ;; mutable session command registry
 (struct-out command-registry)
 make-command-registry
 command-registry-ref command-registry-set! command-registry-remove!
 command-registry-names command-registry-commands
 command-registry->table command-registry-overlay!
 command-env-ref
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


;; ── mutable session command registry ──────────────────────────────────

;; The registry is the live command environment for a shell/s-exp session.
;; Its hash is replaced on each update (never mutated in place), so snapshots
;; remain immutable while readers observe the latest session table.
(struct command-registry ([entries #:mutable]) #:transparent)

(define (initial-entries initial)
  (cond
    [(not initial) (hash)]
    [(command-registry? initial)
     (command-registry-entries initial)]
    [(command-table? initial)
     (command-table-entries initial)]
    [(list? initial)
     (command-table-entries (make-command-table initial))]
    [else
     (error 'make-command-registry
            "expected command table, registry, command list, or #f; got: ~a"
            initial)]))

(define (make-command-registry [initial #f])
  (command-registry (initial-entries initial)))

(define (command-registry-ref reg name)
  (hash-ref (command-registry-entries reg) name #f))

(define (command-registry-set! reg cmd)
  (unless (command-entry? cmd)
    (error 'command-registry-set! "expected command entry, got: ~a" cmd))
  (set-command-registry-entries!
   reg
   (hash-set (command-registry-entries reg)
             (command-entry-name cmd)
             cmd))
  cmd)

(define (command-registry-remove! reg name)
  (define entries (command-registry-entries reg))
  (define existed? (hash-has-key? entries name))
  (when existed?
    (set-command-registry-entries! reg (hash-remove entries name)))
  existed?)

(define (command-registry-names reg)
  (sort (hash-keys (command-registry-entries reg)) string<?))

(define (command-registry-commands reg)
  (hash-values (command-registry-entries reg)))

(define (command-registry->table reg)
  (command-table (command-registry-entries reg)))

(define (command-registry-overlay! reg source)
  (define entries (initial-entries source))
  (set-command-registry-entries!
   reg
   (for/fold ([acc (command-registry-entries reg)])
             ([(name cmd) (in-hash entries)])
     (hash-set acc name cmd)))
  reg)

;; Resolve a command name against either immutable table or live registry.
(define (command-env-ref env name)
  (cond
    [(command-registry? env) (command-registry-ref env name)]
    [(command-table? env) (command-table-ref env name)]
    [(hash? env) (hash-ref env name #f)]
    [else (error 'command-env-ref "expected command table/registry, got: ~a" env)]))
