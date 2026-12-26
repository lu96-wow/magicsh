#lang racket

;;; magicsh/settings.rkt - centralized user-facing app settings (pure data)
;;;
;;; The configuration surface is intentionally tiny: completion and docs
;;; switches, plus the few internal UI tunables that belong to those features.
;;; External file loading is deliberately not implemented yet; callers can
;;; construct/overlay settings values in code (boot-r or tests) and pass them
;;; into the UI state.
;;;
;;; This is separate from:
;;;   * env/config-env      : shell variables/commands/metadata snapshots
;;;   * ui/profile          : theme/prompt/keymap/input-mode display profile
;;;   * tty/terminal        : host terminal capabilities

(provide
 (struct-out completion-settings)
 (struct-out docs-settings)
 (struct-out app-settings)
 default-completion-settings
 default-docs-settings
 default-settings
 make-app-settings)

(struct completion-settings
  (enabled?       ; master switch for completion UI/actions
   shell-enabled? ; allow Tab-triggered shell completion
   repl-auto?     ; allow debounced auto-completion while typing in repl
   delay-ms      ; debounce delay for repl auto-completion
   max-rows)     ; visible candidate rows (window adds 2 border rows)
  #:transparent)

(struct docs-settings
  (enabled?            ; master switch for docs window/queries/follow
   follow-completion?  ; let completion selection update an already-open docs
   preferred-height   ; preferred docs window height (including border)
   history-limit)     ; max docs history entries before FIFO trimming
  #:transparent)

(struct app-settings
  (completion
   docs)
  #:transparent)

(define default-completion-settings
  (completion-settings #t #t #t 600 6))

(define default-docs-settings
  (docs-settings #t #t 10 20))

(define default-settings
  (app-settings default-completion-settings default-docs-settings))

(define (check-bool who label v)
  (unless (boolean? v)
    (error who "~a must be a boolean, got: ~s" label v))
  v)

(define (check-positive-int who label v)
  (unless (and (exact-integer? v) (positive? v))
    (error who "~a must be a positive integer, got: ~s" label v))
  v)

;; Convenience constructor.  The external config file (when added) should
;; only expose the boolean switches; sizes/delays stay programmatic tunables
;; with these defaults.
(define (make-app-settings
         #:completion-enabled? [completion-enabled? #t]
         #:completion-shell-enabled? [completion-shell-enabled? #t]
         #:completion-repl-auto? [completion-repl-auto? #t]
         #:completion-delay-ms [completion-delay-ms 600]
         #:completion-max-rows [completion-max-rows 6]
         #:docs-enabled? [docs-enabled? #t]
         #:docs-follow-completion? [docs-follow-completion? #t]
         #:docs-preferred-height [docs-preferred-height 10]
         #:docs-history-limit [docs-history-limit 20])
  (app-settings
   (completion-settings
    (check-bool 'make-app-settings "completion-enabled?" completion-enabled?)
    (check-bool 'make-app-settings "completion-shell-enabled?" completion-shell-enabled?)
    (check-bool 'make-app-settings "completion-repl-auto?" completion-repl-auto?)
    (check-positive-int 'make-app-settings "completion-delay-ms" completion-delay-ms)
    (check-positive-int 'make-app-settings "completion-max-rows" completion-max-rows))
   (docs-settings
    (check-bool 'make-app-settings "docs-enabled?" docs-enabled?)
    (check-bool 'make-app-settings "docs-follow-completion?" docs-follow-completion?)
    (check-positive-int 'make-app-settings "docs-preferred-height" docs-preferred-height)
    (check-positive-int 'make-app-settings "docs-history-limit" docs-history-limit))))
