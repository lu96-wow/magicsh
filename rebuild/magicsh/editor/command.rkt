#lang racket

;;; rebuild/magicsh/editor/command.rkt - editor transition and editor-command records

(provide
 (struct-out transition)
 outcome-transition
 (struct-out command) make-command)

(struct transition (state outcome effects) #:transparent)

(define (outcome-transition state outcome [effects '()])
  (transition state outcome effects))

(struct command (name handler) #:transparent)

(define (make-command name handler)
  (unless (symbol? name)
    (error 'make-command "command name must be a symbol, got: ~s" name))
  (unless (procedure? handler)
    (error 'make-command "command handler must be a procedure"))
  (command name handler))
