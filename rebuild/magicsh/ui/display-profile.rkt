#lang racket

;;; rebuild/magicsh/ui/display-profile.rkt
;;;
;;; Display configuration is modeled as pure, overlayable data, separately
;;; from config-env.  Theme/prompt/keymap/input-mode tokens are resolved by
;;; the display runtime (theme.rkt / prompt.rkt / input-mode.rkt), while
;;; panels/commands/handlers are pure specs or host-side references.

(require racket/list
         "../editor/command.rkt"
         "../editor/keymap.rkt")

(provide
 (struct-out display-profile)
 empty-display-profile
 default-display-profile
 display-profile-overlay
 display-profile-theme-ref
 display-profile-prompt-ref
 display-profile-input-mode-ref
 display-profile-keymap-layer
 display-profile-command-ref
 display-profile-handler-ref)

(struct display-profile
  (theme          ; hash role -> face | theme-token
   prompt         ; hash mode -> prompt-spec | prompt-token
   keymap         ; hash layer -> keymap | token
   input-modes    ; hash mode-name -> input-mode | mode-token
   panels         ; listof panel-spec
   commands       ; hash command-name -> handler/procedure/token
   handlers       ; hash event-kind -> handler spec/procedure
   meta)          ; provenance / version
  #:transparent)

(define (builtin-command name)
  (make-command name (λ args (void))))

(define (default-keymap-layer bindings)
  (compile-keymap
   (for/list ([b (in-list bindings)])
     (binding (car b) (builtin-command (cdr b))))))

(define default-global-keymap
  (default-keymap-layer
   '(("enter" . submit)
     ("C-c" . cancel)
     ("escape" . cancel)
     ("C-t" . toggle-mode)
     ("backspace" . backspace)
     ("C-l" . clear-notices))))

(define empty-display-profile
  (display-profile (hash) (hash) (hash) (hash) '() (hash) (hash) (hash)))

(define default-display-profile
  (display-profile
   (hash 'accent 'default
         'error 'default
         'prompt 'default
         'bracket-0 'default)
   (hash 'shell 'default-shell-prompt
         'sexp 'default-sexp-prompt)
   (hash 'global default-global-keymap
         'editor (make-keymap)
         'shell (make-keymap)
         'sexp (make-keymap))
   (hash 'shell 'shell-mode
         'sexp 'sexp-mode)
   '()
   (hash)
   (hash)
   (hash 'profile 'default)))

(define (hash-overlay base overlay)
  (for/fold ([acc base]) ([(k v) (in-hash overlay)])
    (hash-set acc k v)))

(define (overlay-keymap-field base overlay)
  (for/fold ([acc base]) ([(k v) (in-hash overlay)])
    (define old (hash-ref acc k #f))
    (hash-set acc k
              (if (and (keymap? old) (keymap? v))
                  (keymap+ old v)
                  v))))

(define (display-profile-overlay base overlay)
  (unless (display-profile? base)
    (error 'display-profile-overlay "expected display-profile, got: ~s" base))
  (unless (display-profile? overlay)
    (error 'display-profile-overlay "expected display-profile, got: ~s" overlay))
  (display-profile
   (hash-overlay (display-profile-theme base) (display-profile-theme overlay))
   (hash-overlay (display-profile-prompt base) (display-profile-prompt overlay))
   (overlay-keymap-field (display-profile-keymap base)
                         (display-profile-keymap overlay))
   (hash-overlay (display-profile-input-modes base)
                 (display-profile-input-modes overlay))
   (append (display-profile-panels base) (display-profile-panels overlay))
   (hash-overlay (display-profile-commands base)
                 (display-profile-commands overlay))
   (hash-overlay (display-profile-handlers base)
                 (display-profile-handlers overlay))
   (hash-overlay (display-profile-meta base) (display-profile-meta overlay))))

(define (display-profile-theme-ref profile role [default #f])
  (hash-ref (display-profile-theme profile) role default))

(define (display-profile-prompt-ref profile mode [default #f])
  (hash-ref (display-profile-prompt profile) mode default))

(define (display-profile-input-mode-ref profile mode [default #f])
  (hash-ref (display-profile-input-modes profile) mode default))

(define (display-profile-keymap-layer profile layer)
  (hash-ref (display-profile-keymap profile) layer #f))

(define (display-profile-command-ref profile name [default #f])
  (hash-ref (display-profile-commands profile) name default))

(define (display-profile-handler-ref profile kind [default #f])
  (hash-ref (display-profile-handlers profile) kind default))
