#lang racket

;;; rebuild/magicsh/ui/panels.rkt
;;;
;;; Declarative panel specs and built-in panels (notices, help, config diff).

(require racket/list
         racket/string
         (only-in tui/base-char/screen/width char-width)
         "display-command.rkt"
         "../env/snapshot.rkt"
         "display-profile.rkt"
         "surface.rkt"
         "styled.rkt"
         "geometry.rkt"
         "panel.rkt")

(provide
 (struct-out panel-placement)
 (struct-out panel-spec)
 (struct-out panel-ctx)
 make-panel-spec
 make-panel-placement
 placement-float placement-bottom placement-absolute
 place-panel-placement
 panel-spec->
 plain-lines->screen
 notice-panel-spec
 help-panel-spec
 config-diff-panel-spec
 config-diff->lines
 make-config-diff-panel
 help-lines)

(struct panel-placement
  (anchor x y width height deep borders)
  #:transparent)

(define (make-panel-placement anchor
                              #:x [x #f]
                              #:y [y #f]
                              #:width [width 40]
                              #:height [height 8]
                              #:deep [deep 10]
                              #:borders [borders '()])
  (panel-placement anchor x y width height deep borders))

(define (placement-float width height [deep 10] [anchor 'center])
  (make-panel-placement anchor #:width width #:height height #:deep deep))

(define (placement-bottom width height [deep 5])
  (make-panel-placement 'bottom #:width width #:height height #:deep deep))

(define (placement-absolute x y width height [deep 10])
  (make-panel-placement 'absolute #:x x #:y y #:width width #:height height #:deep deep))

(struct panel-spec
  (id placement render keymap events meta)
  #:transparent)

(struct panel-ctx
  (surface-ctx state width height notice-lines config-diff)
  #:transparent)

(define (make-panel-spec id placement render
                         #:keymap [keymap #f]
                         #:events [events #f]
                         #:meta [meta (hash)])
  (unless (symbol? id) (error 'make-panel-spec "panel id must be symbol"))
  (unless (panel-placement? placement)
    (error 'make-panel-spec "placement must be panel-placement"))
  (unless (procedure? render)
    (error 'make-panel-spec "render must be procedure"))
  (panel-spec id placement render keymap events meta))

(define (clamp v lo hi) (max lo (min hi v)))

(define (place-panel-placement p rows cols)
  (define pw (clamp (panel-placement-width p) 1 cols))
  (define ph (clamp (panel-placement-height p) 1 rows))
  (define-values (x y)
    (case (panel-placement-anchor p)
      [(absolute)
       (values (clamp (or (panel-placement-x p) 0) 0 (max 0 (- cols pw)))
               (clamp (or (panel-placement-y p) 0) 0 (max 0 (- rows ph))))]
      [(center)
       (values (quotient (- cols pw) 2) (quotient (- rows ph) 2))]
      [(top)
       (values (quotient (- cols pw) 2) 0)]
      [(bottom)
       (values (quotient (- cols pw) 2) (max 0 (- rows ph)))]
      [(bottom-left)
       (values 0 (max 0 (- rows ph)))]
      [(top-right)
       (values (max 0 (- cols pw)) 0)]
      [else
       (values (quotient (- cols pw) 2) (quotient (- rows ph) 2))]))
  (rect x y pw ph))

(define (plain-lines->screen lines width height)
  (define rows
    (for/vector ([r (in-range height)])
      (define line (if (< r (length lines)) (list-ref lines r) ""))
      (define truncated
        (let loop ([i 0] [w 0] [acc '()])
          (cond
            [(>= i (string-length line)) (list->string (reverse acc))]
            [else
             (define ch (string-ref line i))
             (define cw (char-width ch))
             (if (<= (+ w cw) width)
                 (loop (add1 i) (+ w cw) (cons ch acc))
                 (list->string (reverse acc)))])))
      (if (string=? truncated "") '()
          (list (make-run 0 truncated #f)))))
  (make-screen width height rows '() '()))

;; Convert a panel-spec to a concrete ui/panel panel for the given base size.
(define (panel-spec-> spec pctx rows cols)
  (define placement (panel-spec-placement spec))
  (define rect (place-panel-placement placement rows cols))
  (define borders (panel-placement-borders placement))
  (define content-w (max 1 (- (rect-w rect)
                              (if (memq 'left borders) 1 0)
                              (if (memq 'right borders) 1 0))))
  (define content-h (max 1 (- (rect-h rect)
                              (if (memq 'up borders) 1 0)
                              (if (memq 'down borders) 1 0))))
  (define pctx* (panel-ctx (panel-ctx-surface-ctx pctx)
                           (panel-ctx-state pctx)
                           content-w content-h
                           (panel-ctx-notice-lines pctx)
                           (panel-ctx-config-diff pctx)))
  (define content ((panel-spec-render spec) pctx*))
  (make-panel (panel-spec-id spec) rect
              #:deep (panel-placement-deep placement)
              #:borders borders
              #:border-face #f
              #:content content))

;; ── built-in panels ───────────────────────────────────────────────────

(define (notice-panel-spec
         #:width [width 48]
         #:height [height 5])
  (make-panel-spec
   'notice
   (placement-bottom width height 5)
   (λ (pctx)
     (define lines (panel-ctx-notice-lines pctx))
     (plain-lines->screen lines
                          (panel-ctx-width pctx)
                          (panel-ctx-height pctx)))))

(define help-lines
  (append
   '("magicsh display surface"
     "Enter      submit"
     "C-t        toggle shell/s-exp mode"
     "C-c / Esc  cancel input"
     "C-l        clear notices"
     "Backspace  delete char"
     "")
   (map display-command-help-line display-command-docs)))

(define (help-panel-spec #:width [width 64] #:height [height 18])
  (make-panel-spec
   'help
   (placement-float width height 20 'center)
   (λ (pctx)
     (plain-lines->screen help-lines
                          (panel-ctx-width pctx)
                          (panel-ctx-height pctx)))))

(define (diff-list->line label items)
  (and (pair? items)
       (format "~a: ~a" label (string-join (map (λ (v) (format "~a" v)) items) " "))))

(define (config-diff->lines diff)
  (unless (config-diff? diff)
    (error 'config-diff->lines "expected config-diff"))
  (define candidates
    (list
     (diff-list->line "added-defs" (config-diff-added-defs diff))
     (diff-list->line "removed-defs" (config-diff-removed-defs diff))
     (diff-list->line "changed-defs" (config-diff-changed-defs diff))
     (diff-list->line "added-bindings" (config-diff-added-bindings diff))
     (diff-list->line "removed-bindings" (config-diff-removed-bindings diff))
     (diff-list->line "changed-bindings" (config-diff-changed-bindings diff))
     (diff-list->line "added-vars" (config-diff-added-vars diff))
     (diff-list->line "removed-vars" (config-diff-removed-vars diff))
     (diff-list->line "changed-vars" (config-diff-changed-vars diff))
     (diff-list->line "exports-changed" (config-diff-exports-changed diff))
     (and (config-diff-options-changed diff) "options-changed: yes")
     (and (config-diff-meta-changed diff) "meta-changed: yes")))
  (define lines (filter values candidates))
  (if (null? lines)
      '("config-env diff: (no changes)")
      (append '("config-env diff") lines)))

(define (config-diff-panel-spec #:width [width 60] #:height [height 10])
  (make-panel-spec
   'config-diff
   (placement-float width height 30 'center)
   (λ (pctx)
     (define diff (panel-ctx-config-diff pctx))
     (define lines (if diff (config-diff->lines diff) '("no config diff")))
     (plain-lines->screen lines
                          (panel-ctx-width pctx)
                          (panel-ctx-height pctx)))))

(define (make-config-diff-panel diff
                                #:width [width 60]
                                #:height [height 10])
  (make-panel-spec
   'config-diff
   (placement-float width height 30 'center)
   (λ (pctx)
     (plain-lines->screen (config-diff->lines diff)
                          (panel-ctx-width pctx)
                          (panel-ctx-height pctx)))))
