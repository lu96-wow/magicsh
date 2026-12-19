#lang racket

;;; rebuild/magicsh/ui/display-profile.rkt
;;;
;;; Display configuration is modeled as pure, overlayable data, separately
;;; from config-env.  Theme/prompt/keymap/input-mode tokens are resolved by the
;;; display runtime; panels and commands are pure specs or function values.
;;; Named commands may be overridden by the user (symbol keys for key/UI
;;; commands, string keys for colon commands).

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
 display-profile-command-ref)

(struct display-profile
  (theme          ; hash role -> face | theme-token
   prompt         ; hash mode -> prompt-spec | prompt-token
   keymap         ; hash layer -> keymap
   input-modes    ; hash mode-name -> input-mode | mode-token
   panels         ; listof panel-spec
   commands       ; hash name -> procedure (UI/colon command overrides)
   meta)          ; provenance / version
  #:transparent)

(define empty-display-profile
  (display-profile (hash) (hash) (hash) (hash) '() (hash) (hash)))

(define default-display-profile
  (display-profile
   (hash 'accent 'default
         'error 'default
         'prompt 'default
         'bracket-depth-0 'default)
   (hash 'shell 'default-shell-prompt
         'sexp 'default-sexp-prompt)
   (hash)
   (hash 'shell 'shell-mode
         'sexp 'sexp-mode)
   '()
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

