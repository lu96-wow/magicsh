#lang racket

;;; magicsh/ui/core/input-mode.rkt - pure input-mode specs

(require "../profile/display-profile.rkt")

(provide
 (struct-out input-mode)
 make-input-mode
 default-shell-mode default-sexp-mode
 builtin-input-mode
 resolve-input-mode)

(struct input-mode
  (name           ; symbol
   kind           ; 'line | 'sexp | custom
   prompt-key     ; mode key used in profile.prompt
   locked?        ; #t means explicit locked mode (only toggle leaves it)
   submit-policy  ; 'always | 'balanced | 'nonblank
   meta)
  #:transparent)

(define (make-input-mode name kind
                         #:prompt-key [prompt-key name]
                         #:locked? [locked? #f]
                         #:submit-policy [submit-policy 'always]
                         #:meta [meta (hash)])
  (unless (symbol? name)
    (error 'make-input-mode "mode name must be a symbol"))
  (unless (symbol? kind)
    (error 'make-input-mode "mode kind must be a symbol"))
  (unless (memq submit-policy '(always balanced nonblank))
    (error 'make-input-mode "invalid submit-policy: ~s" submit-policy))
  (input-mode name kind prompt-key locked? submit-policy meta))

(define default-shell-mode
  (make-input-mode 'shell 'line
                   #:prompt-key 'shell
                   #:locked? #f
                   #:submit-policy 'always))

(define default-sexp-mode
  (make-input-mode 'sexp 'sexp
                   #:prompt-key 'sexp
                   #:locked? #f
                   #:submit-policy 'balanced))

(define (builtin-input-mode token)
  (case token
    [(shell-mode shell) default-shell-mode]
    [(sexp-mode sexp) default-sexp-mode]
    [else #f]))

(define (resolve-input-mode profile mode-name)
  (define raw (display-profile-input-mode-ref profile mode-name #f))
  (cond
    [(input-mode? raw) raw]
    [(symbol? raw)
     (or (builtin-input-mode raw)
         default-shell-mode)]
    [(eq? mode-name 'sexp) default-sexp-mode]
    [else default-shell-mode]))
