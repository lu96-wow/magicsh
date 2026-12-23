#lang racket

;;; magicsh/ui/profile/profile-view.rkt
;;;
;;; Presentation helpers that resolve display-profile data into values the
;;; default UI can use:
;;;   * profile keymap = default editor keymap overlaid with profile layers
;;;   * active theme face lookup with default-theme fallback
;;;   * prompt line resolution (session prompt generator + profile override)

(require racket/list
         (prefix-in tui: tui)
         (only-in tui/base-char/screen/width char-width)
         "display-profile.rkt"
         "../render/theme.rkt"
         "../render/prompt.rkt"
         "../render/styled.rkt"
         "../../prompt.rkt"
         "../../racket/context.rkt"
         "../../editor/keymap.rkt"
         "../../editor/command.rkt"
         "../../editor/commands.rkt"
         "../../env/runtime.rkt"
         "../../session.rkt")

(provide
 profile->keymap
 theme-role-face
 theme-face-override
 profile-prompt-line
 prompt-display-width)

(define (ui-command name)
  (make-command name (λ args (void))))

(define default-ui-global-keymap
  (compile-keymap
   (list (binding "escape" command-cancel)
         (binding "C-l" (ui-command 'clear-notices))
         (binding "C-d" (ui-command 'toggle-docs))
         (binding "C-g" (ui-command 'docs-close))
         (binding "C-o" (ui-command 'focus-completion))
         ;; Focus cycles by input-area + bottom-stack order.
         (binding "C-down" (ui-command 'focus-next))
         (binding "C-up" (ui-command 'focus-prev)))))

;; Keymap layer active when the completion window owns focus.  The controller
;; maps these command names to the completion-state operations; global stays
;; available underneath (C-o / F6 / C-l ...).
(define default-ui-completion-keymap
  (compile-keymap
   (list (binding "up" (ui-command 'completion-up))
         (binding "down" (ui-command 'completion-down))
         (binding "tab" (ui-command 'completion-next))
         (binding "enter" (ui-command 'completion-accept))
         (binding "escape" (ui-command 'completion-close))
         (binding "C-g" (ui-command 'completion-close))
         (binding "C-d" (ui-command 'toggle-docs)))))

(define default-ui-docs-keymap
  (compile-keymap
   (list (binding "C-d" (ui-command 'toggle-docs))
         (binding "C-g" (ui-command 'docs-close))
         (binding "escape" (ui-command 'docs-close))
         (binding "C-left" (ui-command 'docs-history-prev))
         (binding "C-right" (ui-command 'docs-history-next))
         (binding "C-p" (ui-command 'docs-history-prev))
         (binding "C-n" (ui-command 'docs-history-next))
         (binding "C-l" (ui-command 'docs-toggle-lock)))))

(define (layer-with-bindings lkm layer bindings)
  (layered-keymap-set-layer
   lkm layer
   (keymap+ (layered-keymap-layer lkm layer) (compile-keymap bindings))))

(define default-ui-notices-keymap
  (compile-keymap
   (list (binding "C-g" (ui-command 'notices-close))
         (binding "escape" (ui-command 'notices-close)))))

(define default-ui-layered-keymap
  (let* ([base (layered-keymap-set-layer
                (layered-keymap-set-layer default-layered-keymap
                                          'global default-ui-global-keymap)
                'completion default-ui-completion-keymap)]
         [base (layered-keymap-set-layer base 'docs default-ui-docs-keymap)]
         [base (layered-keymap-set-layer base 'notices default-ui-notices-keymap)])
    (layer-with-bindings
     (layer-with-bindings base 'shell (list (binding "C-d" (ui-command 'toggle-docs))))
     'repl (list (binding "C-d" (ui-command 'toggle-docs))))))

(define profile-keymap-cache (make-ephemeron-hasheq))

(define (profile->keymap profile)
  (or (hash-ref profile-keymap-cache profile #f)
      (let ([lkm
             (for/fold ([lkm default-ui-layered-keymap])
                       ([(layer km) (in-hash (display-profile-keymap profile))])
               (cond
                 [(keymap? km)
                  (define existing (layered-keymap-layer lkm layer))
                  (layered-keymap-set-layer lkm layer (keymap+ existing km))]
                 [else lkm]))])
        (hash-set! profile-keymap-cache profile lkm)
        lkm)))

(define (theme-role-face theme role)
  (define raw (and (hash? theme) (hash-ref theme role #f)))
  (cond
    [(face? raw) raw]
    [(and (symbol? raw) (not (eq? raw 'default))) (theme-token->face raw)]
    [else (hash-ref default-theme role (hash-ref default-theme 'default))]))

;; Scanner role override for the active display-profile theme.  Only roles
;; explicitly defined by the theme produce a face; #f tells ui/syntax-theme.rkt
;; to fall back to its built-in scanner palette (word-color-N, depth-N brackets,
;; detailed syntax roles).  Returning a generic face here would mask every
;; unspecified role with face-empty and erase scanner coloring.
(define (theme-face-override theme)
  (λ (role)
    (define raw (and (hash? theme) (hash-ref theme role #f)))
    (cond
      [(face? raw) raw]
      [(and (symbol? raw) (not (eq? raw 'default))) (theme-token->face raw)]
      [else #f])))

(define (prompt-display-width line)
  (for/sum ([ch (in-string (styled-line-text line))])
    (char-width ch)))

(define (prompt-role-face theme mode)
  (if (eq? mode 'repl)
      (theme-role-face theme 'accent)
      (theme-role-face theme 'prompt)))

(define (resolve-prompt-generator profile ctx)
  (define mode (prompt-context-mode ctx))
  (define profile-gen (display-profile-prompt-ref profile mode #f))
  (define session-gen
    (let ([sess (prompt-context-session ctx)])
      (and (session? sess)
           (prompt-generator-ref (session-racket-context sess) mode))))
  (cond
    [(and profile-gen (prompt-generator? profile-gen)) profile-gen]
    [(and session-gen (prompt-generator? session-gen)) session-gen]
    [else (default-prompt-generator mode)]))

;; Evaluate one generator and normalize its output; any generator error or
;; invalid return type falls back to the built-in generator so a broken user
;; prompt never prevents the input line from being displayed.
(define (evaluate-prompt-generator gen ctx fallback-gen)
  (with-handlers
      ([exn? (λ (_e)
               (prompt-output->styled-line (fallback-gen ctx)))])
    (prompt-output->styled-line (gen ctx))))

(define (theme-role-color? theme sym)
  (and (symbol? sym)
       (or (hash-has-key? default-theme sym)
           (and (hash? theme) (hash-has-key? theme sym)))))

;; Resolve a face whose fg/bg is a theme role symbol (e.g. 'accent, 'muted,
;; 'prompt) to the active theme's concrete face color; ordinary ANSI color
;; symbols such as 'red remain untouched.
(define (resolve-prompt-face theme f)
  (define fg0 (face-fg f))
  (define bg0 (face-bg f))
  (define fg-role (and (theme-role-color? theme fg0)
                       (theme-role-face theme fg0)))
  (define bg-role (and (theme-role-color? theme bg0)
                       (theme-role-face theme bg0)))
  (define fg (if fg-role (face-fg fg-role) fg0))
  (define bg (if bg-role (face-bg bg-role) bg0))
  (define attrs
    (remove-duplicates
     (append (if fg-role (face-attrs fg-role) '())
             (if bg-role (face-attrs bg-role) '())
             (face-attrs f))))
  (make-face #:fg fg #:bg bg #:attrs attrs))

(define (profile-prompt-line profile ctx theme)
  (define mode (prompt-context-mode ctx))
  (define gen (resolve-prompt-generator profile ctx))
  (define line
    (evaluate-prompt-generator gen ctx (default-prompt-generator mode)))
  (define face (prompt-role-face theme mode))
  ;; Unstyled positions inherit the active prompt role face; explicitly
  ;; colored segments keep their own faces (including theme-role colors).
  (styled-line-map-faces
   line
   (λ (f _i _ch)
     (cond
       [(not f) face]
       [else (resolve-prompt-face theme f)]))))
