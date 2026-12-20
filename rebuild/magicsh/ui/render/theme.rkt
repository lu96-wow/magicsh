#lang racket

;;; magicsh/ui/render/theme.rkt
;;;
;;; Resolve display-profile theme roles/tokens to semantic faces.  Faces carry
;;; no ANSI bytes; output/sink serializes them at the outer edge.

(require "styled.rkt"
         "../profile/display-profile.rkt")

(provide
 default-theme
 theme-token->face
 resolve-theme-face
 resolve-theme
 theme-preset
 theme-preset-names)

(define default-theme
  (hash
   'default        face-empty
   'accent         (make-face #:fg (rgb 120 180 240) #:attrs '(bold))
   'prompt         (make-face #:fg (rgb 150 196 236) #:attrs '(bold))
   'error          (make-face #:fg (rgb 230 110 110))
   'notice         (make-face #:fg (rgb 235 190 110))
   'muted          (make-face #:fg (rgb 120 120 130))
   'selection      (make-face #:bg (rgb 48 56 84))
   'bracket-depth-0 (make-face #:bg (rgb 36 40 58))
   'bracket-depth-1 (make-face #:bg (rgb 28 47 49))
   'syntax-comment (make-face #:fg (rgb 120 120 130) #:attrs '(italic))
   'syntax-string  (make-face #:fg (rgb 190 220 140))
   'syntax-number  (make-face #:fg (rgb 200 170 240))
   'syntax-keyword (make-face #:fg (rgb 230 150 180))
   'syntax-variable (make-face #:fg (rgb 150 196 236))
   'syntax-operator (make-face #:fg (rgb 166 182 236))
   'syntax-function (make-face #:fg (rgb 190 220 140))
   'window-border (make-face #:fg (rgb 120 120 130))
   'completion (make-face #:fg (rgb 200 200 210))
   'completion-selected (make-face #:fg (rgb 10 10 10)
                                  #:bg (rgb 120 180 240)
                                  #:attrs '(bold))
   'docs-title (make-face #:fg (rgb 130 220 150) #:attrs '(bold))
   'docs-section (make-face #:fg (rgb 120 180 240) #:attrs '(bold))
   'docs-signature (make-face #:fg (rgb 190 220 140))
   'docs-body (make-face #:fg (rgb 205 210 220))
   'docs-dim (make-face #:fg (rgb 140 150 165))
   'docs-error (make-face #:fg (rgb 230 110 110))))

(define (theme-token->face token)
  (cond
    [(not token) #f]
    [(face? token) token]
    [(symbol? token) (hash-ref default-theme token (hash-ref default-theme 'default))]
    [else #f]))

(define (resolve-theme-face profile role)
  (define token (display-profile-theme-ref profile role 'default))
  ;; A `default token means "use the built-in face for this role", not the
  ;; generic face-empty default.
  (cond
    [(face? token) token]
    [(and (symbol? token) (not (eq? token 'default)))
     (theme-token->face token)]
    [else
     (hash-ref default-theme role (hash-ref default-theme 'default))]))

(define (resolve-theme profile)
  (for/hash ([(role _token) (in-hash (display-profile-theme profile))])
    (values role (resolve-theme-face profile role))))

;; ── hot-switchable theme presets ──────────────────────────────────────

(define (theme-preset name)
  (case name
    [(default) default-theme]
    [(bright)
     (hash 'default (make-face #:fg (rgb 230 235 245))
           'accent (make-face #:fg (rgb 120 200 255) #:attrs '(bold))
           'prompt (make-face #:fg (rgb 130 220 255) #:attrs '(bold))
           'error (make-face #:fg (rgb 255 110 110) #:attrs '(bold))
           'notice (make-face #:fg (rgb 255 220 120) #:attrs '(bold))
           'selection (make-face #:bg (rgb 72 90 140))
           'bracket-depth-0 (make-face #:bg (rgb 48 60 96))
           'syntax-comment (make-face #:fg (rgb 150 160 180) #:attrs '(italic))
           'syntax-string (make-face #:fg (rgb 200 240 150))
           'syntax-number (make-face #:fg (rgb 220 180 255))
           'syntax-keyword (make-face #:fg (rgb 255 160 200)))]
    [(mono)
     (hash 'default (make-face #:attrs '(bold))
           'accent (make-face #:attrs '(bold underline))
           'prompt (make-face #:attrs '(bold))
           'error (make-face #:attrs '(bold reverse))
           'notice (make-face #:attrs '(underline))
           'syntax-comment (make-face #:attrs '(dim italic))
           'syntax-string (make-face #:attrs '(underline))
           'syntax-keyword (make-face #:attrs '(bold)))]
    [(solarized)
     (hash 'default (make-face #:fg (rgb 131 148 150))
           'accent (make-face #:fg (rgb 38 139 210) #:attrs '(bold))
           'prompt (make-face #:fg (rgb 42 161 152) #:attrs '(bold))
           'error (make-face #:fg (rgb 220 50 47) #:attrs '(bold))
           'notice (make-face #:fg (rgb 181 137 0))
           'syntax-comment (make-face #:fg (rgb 88 110 117) #:attrs '(italic))
           'syntax-string (make-face #:fg (rgb 42 161 152))
           'syntax-number (make-face #:fg (rgb 108 113 196))
           'syntax-keyword (make-face #:fg (rgb 211 54 130)))]
    [else #f]))

(define theme-preset-names '(default bright mono solarized))
