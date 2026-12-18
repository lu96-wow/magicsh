#lang racket

;;; magicsh - shell environment and process-environment synchronization

(require "state.rkt"
         "control.rkt"
         "../global-state.rkt")

(provide
 initial-shell-state
 env-lookup environment-list env-set! env-unset!
 sync-shell-state!)

(define (initial-shell-state)
  ;; Process env/cwd come from Racket's ambient state, but shell-only state
  ;; (positional parameters and function definitions) persists across inputs.
  (define prev (global-shell-state))
  (define fresh (refresh-global-state-from-process!))
  (define args (shell-state-args prev))
  (define functions (shell-state-functions prev))
  (cond
    [(or (pair? args) (pair? (hash-keys functions)))
     (define st
       (shell-state (shell-state-env fresh)
                    (shell-state-cwd fresh)
                    (shell-state-status fresh)
                    args
                    functions))
     (set-global-shell-state! st)
     st]
    [else fresh]))

(define (env-lookup st)
  (λ (name) (shell-state-ref st name)))

(define (environment-list env)
  (append
   (for/list ([(name value) (in-hash env)])
     (bytes-append (string->bytes/locale name (char->integer #\?))
                   #"="
                   (string->bytes/locale value (char->integer #\?))))
   (list #f)))

(define (env-set! name value)
  (environment-variables-set!
   (current-environment-variables)
   (string->bytes/locale name (char->integer #\?))
   (if value (string->bytes/locale value (char->integer #\?)) #f)
   void))

(define (env-unset! name)
  (with-handlers ([exn? void])
    (environment-variables-set!
     (current-environment-variables)
     (string->bytes/locale name (char->integer #\?))
     #f
     void)))

(define (sync-shell-state! st)
  (define cwd (shell-state-cwd st))
  (when (directory-exists? cwd)
    (current-directory cwd))
  (define ev (current-environment-variables))
  (define env (shell-state-env st))
  ;; remove variables that disappeared from the shell env
  (for ([bname (in-list (environment-variables-names ev))])
    (define name (bytes->string/locale bname #\?))
    (unless (hash-has-key? env name)
      (env-unset! name)))
  (for ([(name value) (in-hash env)])
    (env-set! name value))
  (set-global-shell-state! st)
  (void))
