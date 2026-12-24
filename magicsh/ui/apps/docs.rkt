#lang racket

;;; magicsh/ui/apps/docs.rkt - documentation bottom window application
;;;
;;; Same application pattern as completion.rkt:
;;;   * pure docs state lives in window.meta['docs] (docs/model.rkt)
;;;   * document lines project onto the unified window editor document
;;;   * meta['line-faces] supplies docs-title/docs-section/docs-body/... roles
;;;   * async lookups are submitted through ui-capabilities and results arrive
;;;     later via ui-docs-receive (called from the TUI host loop)
;;;
;;; Core state/stack/render know nothing about docs.

(require racket/list
         racket/path
         racket/string
         "../../env/config.rkt"
         "../../env/command-spec.rkt"
         "../../env/runtime.rkt"
         "../../racket/context.rkt"
         "../../session.rkt"
         "../../settings.rkt"
         "../../editor/model.rkt"
         "../../docs/model.rkt"
         "../../docs/protocol.rkt"
         "../../docs/text.rkt"
         "../../docs/target.rkt"
         "../core/state.rkt"
         "../core/context.rkt"
         "../core/input-view.rkt"
         "../core/window.rkt"
         "../core/stack.rkt")

(provide
 ;; projection onto unified bottom window / state
 ui-state-install-docs
 ui-state-docs
 ui-state-set-docs
 ui-docs-open?
 ui-docs-query
 ui-docs-query-name
 ui-docs-receive
 ui-docs-toggle
 ui-docs-close
 ui-docs-history-step
 ui-docs-toggle-lock)

(define docs-window-id 'docs)
(define docs-layer-id 'docs-layer)

(define (docs-settings-for st)
  (app-settings-docs (ui-state-settings st)))

;; Responsive dock policy: shrink with terminal height (max 40% of rows),
;; never below one content row + borders, and never above preferred-height.
(define docs-height-ratio 0.4)
(define docs-min-height 3)

;; ── window projection ─────────────────────────────────────────────────

(define (docs-window-for w ds [settings default-settings])
  (define lines (docs-state-lines ds))
  (define faces (docs-state-faces ds))
  (define text (string-join (if (null? lines) '("") lines) "\n"))
  (define open? (and (docs-state-open? ds) #t))
  ;; Docs is read-only content: never show a window cursor.
  (define w0 (window-set-show-cursor w #f))
  (define same-text? (string=? (window-text w0) text))
  (define w1 (if same-text? w0 (window-set-text w0 text)))
  (define w2 (if same-text?
                 w1
                 (window-set-point
                  (window-set-left-column (window-set-top-line w1 0) 0)
                  0 0)))
  (define w3 (window-set-visible w2 (and open? #t)))
  (define preferred-height
    (docs-settings-preferred-height (app-settings-docs settings)))
  (define w4 (window-set-preferred-height w3 preferred-height))
  (window-set-meta w4
                   (hash-set (hash-set (window-meta w4) 'docs ds)
                             'line-faces faces)))

(define (docs-default-window [settings default-settings])
  (docs-window-for
   (make-window docs-window-id 'docs
                #:text docs-empty-title
                #:top-line 0 #:left-column 0
                #:visible? #f #:focusable? #t #:show-cursor? #f
                #:preferred-height
                (docs-settings-preferred-height
                 (app-settings-docs settings))
                #:borders '(up right down left)
                #:face 'window-border
                #:meta (hash))
   empty-docs-state
   settings))

(define (stack-docs stack)
  (define w (bottom-stack-ref stack docs-window-id))
  (define d (and w (hash-ref (window-meta w) 'docs #f)))
  (if (docs-state? d) d empty-docs-state))

(define (ui-state-docs st)
  (stack-docs (ui-state-stack st)))

;; Install the hidden default docs window (above completion in stack order).
(define (ui-state-install-docs st)
  (define stack (ui-state-stack st))
  (if (bottom-stack-ref stack docs-window-id)
      st
      (ui-state-set-stack
       st
       (bottom-stack-add-layer
        stack
        (make-bottom-layer
         docs-layer-id
         (list (docs-default-window (ui-state-settings st)))
         #:height-ratio docs-height-ratio
         #:min-height docs-min-height)
        #:position 'top))))

(define (ui-state-set-docs st ds)
  (unless (docs-state? ds)
    (error 'ui-state-set-docs "expected docs-state, got: ~s" ds))
  (define settings (ui-state-settings st))
  (define stack (ui-state-stack st))
  (define stack*
    (if (bottom-stack-ref stack docs-window-id)
        (bottom-stack-update-window
         stack docs-window-id
         (λ (w) (docs-window-for w ds settings)))
        (bottom-stack-add-layer
         stack
         (make-bottom-layer
          docs-layer-id
          (list (docs-window-for (docs-default-window settings) ds settings))
          #:height-ratio docs-height-ratio
          #:min-height docs-min-height)
         #:position 'top)))
  (ui-state-set-stack st stack*))

(define (ui-docs-open? st)
  (docs-state-open? (ui-state-docs st)))

;; ── input target extraction ───────────────────────────────────────────

(define (docs-cursor-target st ctx)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define p (input-view-cursor-point iv))
  (define line (point-line p))
  (define col (point-column p))
  (define line-text (input-view-line-text iv line))
  (define session (ui-context-session ctx))
  (define cfg (session-config-env session))
  (define rctx (session-racket-context session))
  (define rt (session-runtime-env session))
  (define modules (racket-context-requires rctx))
  (docs-target-at mode line-text col cfg modules
                  #:text (input-view-text iv)
                  #:session-defs (racket-context-local-defs rctx)
                  #:specs (racket-context-require-specs rctx)
                  #:base-dir (runtime-env-cwd rt)
                  #:cache (racket-context-cache rctx)))

(define (docs-request-for-target id target)
  (define kind (doc-target-kind target))
  (define meta (doc-target-meta target))
  (define service
    (case kind
      [(external) 'man]
      [(racket-library) 'racket]
      [else
       (error 'docs-request-for-target
              "local docs target cannot be submitted to async helper: ~s"
              kind)]))
  (make-docs-request #:id id
                     #:service service
                     #:name (doc-target-name target)
                     #:query-name (docs-target-query-name target)
                     #:target-kind kind
                     #:source (doc-target-source target)
                     #:modules (hash-ref meta 'modules '())))

(define (docs-preview-lines target)
  (define name (doc-target-name target))
  (define section (if (eq? (doc-target-kind target) 'external)
                      section-man-1
                      section-docs))
  (list name section docs-loading-line))

(define (docs-no-target-state ds)
  (docs-state-set-open
   (docs-state-show-failure ds (docs-no-target-lines))
   #t))

;; Resolve an explicit name (e.g. the selected completion candidate) using the
;; current input mode, without editing the input text.
(define (docs-target-for-input-name st ctx name)
  (define session (ui-context-session ctx))
  (define cfg (session-config-env session))
  (define rctx (session-racket-context session))
  (define rt (session-runtime-env session))
  (define modules (racket-context-requires rctx))
  (define iv (ui-state-input st))
  (if (eq? (input-view-mode iv) 'repl)
      (docs-target-for-repl-name cfg name modules
                                 #:text (input-view-text iv)
                                 #:session-defs (racket-context-local-defs rctx)
                                 #:specs (racket-context-require-specs rctx)
                                 #:base-dir (runtime-env-cwd rt)
                                 #:cache (racket-context-cache rctx))
      (docs-target-for-shell-name cfg name)))

;; Follow a named target from completion selection.  Default mode is 'follow:
;; locked docs keep their display, failures fall back to the candidate's own
;; diagnostic rather than a stale previous entry.
(define (ui-docs-query-name st ctx name [query-mode 'follow])
  (ui-docs-query-target st ctx (docs-target-for-input-name st ctx name) query-mode))

;; Show docs for the word/command under the input cursor.  Local docs
;; (builtin/sh-def/shell-function/alias/static repl API) complete immediately;
;; external man and Racket library docs are submitted asynchronously.
(define (ui-docs-query st ctx [query-mode 'manual])
  (ui-docs-query-target st ctx (docs-cursor-target st ctx) query-mode))

(define (ui-docs-query-target st ctx target query-mode)
  (define dset (docs-settings-for st))
  (cond
    [(not (docs-settings-enabled? dset)) st]
    [(not target)
     (ui-state-set-docs st (docs-no-target-state (ui-state-docs st)))]
    [else
     (define ds0 (ui-state-docs st))
     (define name (doc-target-name target))
     (define kind (doc-target-kind target))
     (define source (doc-target-source target))
     (define local (doc-target-local-lines target))
     (define current-locked? (docs-state-locked? ds0))
     (define same-displayed?
       ;; Avoid duplicating an already displayed entry when completion follow
       ;; fires repeatedly or when C-d targets the same local doc again.
       ;; Manual external/Racket lookups still re-submit (e.g. retry man page).
       (and (not (docs-state-request-id ds0))
            (let ([dn (docs-state-name ds0)])
              (and dn (string=? dn name)
                   (or (eq? query-mode 'follow) local)))))
     (define same-in-flight?
       (and (not (eq? query-mode 'manual))
            (docs-state-request-id ds0)
            (let ([rn (docs-state-request-name ds0)])
              (and rn (string=? rn name)))))
     (cond
       [same-displayed?
        (ui-state-set-docs st (docs-state-set-open ds0 #t))]
       [(or local (not (memq kind '(external racket-library))))
        ;; local / static doc: complete synchronously
        (define lines (or local
                          (docs-no-documentation-lines name)))
        (define entry (docs-make-entry name kind source lines))
        (define ds1 (docs-history-add (docs-state-set-open ds0 #t)
                                      entry
                                      (or (eq? query-mode 'manual)
                                          (not current-locked?))
                                      (docs-settings-history-limit dset)))
        (ui-state-set-docs st ds1)]
       [same-in-flight?
        ;; Upgrade an in-flight auto query to follow when completion selection
        ;; starts driving the docs window; keep manual priority intact.
        (define ds-open (docs-state-set-open ds0 #t))
        (define ds1
          (if (and (eq? query-mode 'follow)
                   (eq? (docs-state-request-mode ds0) 'auto))
              (struct-copy docs-state ds-open [request-mode 'follow])
              ds-open))
        (ui-state-set-docs st ds1)]
       [else
        (define ds-open (docs-state-set-open ds0 #t))
        (define show-preview?
          (or (eq? query-mode 'manual) (not current-locked?)))
        (define ds-preview
          (if show-preview?
              (docs-state-set-preview ds-open (docs-preview-lines target))
              (docs-state-pending-silent ds-open)))
        (define id (docs-state-next-id ds-preview))
        (define ds1
          (struct-copy docs-state
                       (docs-state-with-request ds-preview id name query-mode)
                       [next-id (add1 id)]))
        ((ui-capabilities-docs-submit (ui-context-capabilities ctx))
         (docs-request-for-target id target))
        (ui-state-set-docs st ds1)])]))

;; Receive one async result (called by tui-loop after docs-ready).
(define (ui-docs-receive st result)
  (define dset (docs-settings-for st))
  (define ds (ui-state-docs st))
  (cond
    [(not (docs-settings-enabled? dset)) st]
    [(not (docs-result? result)) st]
    [(not (equal? (docs-result-id result) (docs-state-request-id ds))) st]
    [else
     (define mode (or (docs-state-request-mode ds) 'manual))
     (define status (docs-result-status result))
     (define cur (docs-current-entry ds))
     (define locked-now? (and cur (docs-entry-locked? cur) #t))
     (cond
       [(eq? status 'ok)
        (define entry
          (docs-make-entry (docs-result-name result)
                           (docs-result-kind result)
                           (docs-result-source result)
                           (docs-result-lines result)
                           (docs-result-meta result)))
        (define display?
          (or (eq? mode 'manual)
              (not locked-now?)))
        (define ds1 (docs-history-add ds entry display?
                                      (docs-settings-history-limit dset)))
        (ui-state-set-docs st (docs-state-set-open ds1 #t))]
       [else
        (define failure-lines (docs-result-lines result))
        (define ds1
          (cond
            [(and locked-now? (not (eq? mode 'manual)))
             (docs-state-clear-pending (docs-state-clear-request ds))]
            [(and (eq? mode 'follow) (not locked-now?))
             (docs-state-show-failure ds failure-lines)]
            [else
             (docs-state-fail-query ds failure-lines)]))
        (ui-state-set-docs st (docs-state-set-open ds1 #t))])]))

(define (ui-docs-toggle st)
  (cond
    [(not (docs-settings-enabled? (docs-settings-for st)))
     (ui-docs-close st)]
    [(ui-docs-open? st)
     (ui-docs-close st)]
    [else
     (ui-state-set-docs
      st (docs-state-set-open (ui-state-docs st) #t))]))

(define (ui-docs-close st)
  (define ds (ui-state-docs st))
  (define ds1 (docs-state-set-open
               (docs-state-clear-pending (docs-state-clear-request ds))
               #f))
  (ui-state-set-docs st ds1))

(define (ui-docs-history-step st step)
  (define ds (ui-state-docs st))
  (define-values (ds* changed?) (docs-history-step ds step))
  (if changed? (ui-state-set-docs st ds*) st))

(define (ui-docs-toggle-lock st)
  (define ds (ui-state-docs st))
  (define-values (ds* _changed? _locked?) (docs-history-toggle-lock ds))
  (ui-state-set-docs st ds*))
