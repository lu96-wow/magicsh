#lang racket

;;; magicsh/ui/apps/completion.rkt - completion application
;;;
;;; Completion is an application built on the generic core:
;;;   * pure completion model: prefix extraction / candidate filter / state move
;;;   * projection of that state onto one unified bottom window:
;;;       window.meta['completion] = completion-state
;;;       window.editor document   = candidate lines
;;;       window.editor cursor     = selected candidate line
;;;       window.top-line          = scroll-start
;;;       window.preferred-height  = outer dock height
;;;       window.meta['line-faces] = selected/normal line roles
;;;   * controller-facing actions (refresh/move/accept/close/key owner)
;;;
;;; Core state/window/stack/render know nothing about completion.

(require racket/list
         racket/string
         (prefix-in tui: tui)
         "../../completion/core.rkt"
         "../../completion/context.rkt"
         "../../completion/shell.rkt"
         "../../completion/repl.rkt"
         "../../session.rkt"
         "../../settings.rkt"
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../../editor/edit.rkt"
         "../core/state.rkt"
         "../core/context.rkt"
         "../core/input-view.rkt"
         "../core/window.rkt"
         "../core/stack.rkt")

(provide
 ;; pure model
 (struct-out completion-state)
 (struct-out completion-pending)
 repl-completion-delay-ms
 empty-completion-state
 completion-closed-state
 completion-prefix-at
 completion-filter
 completion-has-other?
 completion-update-state
 completion-move-state
 completion-max-rows
 completion-preferred-height
 completion-line-faces
 completion-visible-window
 ;; projection onto unified bottom window / state
 ui-state-install-completion
 ui-state-completion
 ui-state-set-completion
 ;; controller actions / key owner
 ui-completion-refresh
 ui-completion-schedule-auto
 ui-completion-auto-pending
 ui-completion-auto-fire
 ui-completion-open?
 ui-completion-close
 ui-completion-move
 ui-completion-accept
 ui-completion-open-and-focus
 ui-completion-key-command)

;; open?          : boolean
;; candidates     : listof string
;; index          : selected candidate index
;; prefix         : current word prefix before cursor
;; prefix-start   : char column where prefix starts on current line
;; target-line    : cursor logical line
;; target-col     : cursor char column
;; scroll-start   : first visible candidate index
;; meta           : provenance / extension data
(struct completion-state
  (open? candidates index prefix prefix-start
   target-line target-col scroll-start meta)
  #:transparent)

;; Centralized defaults live in settings.rkt; keep these exports as aliases
;; for callers/tests that reference the default tunables directly.
(define completion-max-rows
  (completion-settings-max-rows default-completion-settings))

;; Pending debounced auto-completion (repl mode).  `token` identifies the
;; input snapshot that scheduled it; stale timer events are ignored.
(struct completion-pending (token delay-ms) #:transparent)

(define repl-completion-delay-ms
  (completion-settings-delay-ms default-completion-settings))

(define empty-completion-state
  (completion-state #f '() 0 "" 0 0 0 0 (hash)))

(define (completion-closed-state [meta (hash)])
  (completion-state #f '() 0 "" 0 0 0 0 meta))

;; ── pure model ────────────────────────────────────────────────────────

(define (string-prefix? s prefix)
  (and (>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (completion-filter pool prefix)
  (define cleaned
    (remove-duplicates
     (filter (λ (s) (and (string? s) (string-prefix? s prefix))) pool)))
  (sort cleaned string<?))

(define (completion-has-other? candidates prefix)
  (for/or ([c (in-list candidates)]) (not (string=? c prefix))))

;; Build next completion state from current prefix + filtered candidates.
;; Menu opens only for a non-empty prefix with at least one candidate that
;; differs from the typed prefix (otherwise it would just echo the word).
(define (completion-update-state old candidates prefix prefix-start line col)
  (define cands (if (list? candidates) candidates '()))
  (define open? (and (positive? (string-length prefix))
                     (pair? cands)
                     (completion-has-other? cands prefix)))
  (cond
    [(not open?) (completion-closed-state)]
    [else
     (define same-prefix?
       (and (completion-state? old)
            (equal? (completion-state-prefix old) prefix)))
     (define old-index (if same-prefix? (completion-state-index old) 0))
     (define old-scroll (if same-prefix? (completion-state-scroll-start old) 0))
     (define idx (max 0 (min old-index (sub1 (length cands)))))
     (completion-state #t cands idx prefix prefix-start line col
                       (max 0 old-scroll) (hash))]))

;; Pure scroll window: keep selected item inside [start, start+height).
(define (completion-visible-window count index height scroll-start)
  (define h (max 1 height))
  (cond
    [(<= count 0) (values 0 0)]
    [(<= count h) (values 0 count)]
    [else
     (define idx (max 0 (min index (sub1 count))))
     (define max-start (- count h))
     (define start0 (max 0 (min scroll-start max-start)))
     (define start
       (cond
         [(< idx start0) idx]
         [(>= idx (+ start0 h)) (min max-start (add1 (- idx h)))]
         [else start0]))
     (values start (min count (+ start h)))]))

(define (completion-move-state cs step height)
  (cond
    [(or (not (completion-state? cs))
         (not (completion-state-open? cs))
         (null? (completion-state-candidates cs)))
     cs]
    [else
     (define cands (completion-state-candidates cs))
     (define n (length cands))
     (define idx (modulo (+ (completion-state-index cs) step) n))
     (define-values (start _end)
       (completion-visible-window n idx (max 1 height)
                       (completion-state-scroll-start cs)))
     (struct-copy completion-state cs [index idx] [scroll-start start])]))

;; App projection hints for the generic window renderer.
(define (completion-preferred-height cs [settings default-settings])
  (define count (length (completion-state-candidates cs)))
  (define max-rows
    (completion-settings-max-rows (app-settings-completion settings)))
  (if (and (completion-state-open? cs) (positive? count))
      (+ 2 (max 1 (min count max-rows)))
      3))

(define (completion-line-faces cs)
  (define cands (completion-state-candidates cs))
  (define idx (completion-state-index cs))
  (for/list ([i (in-range (length cands))])
    (if (= i idx) 'completion-selected 'completion)))

;; ── projection onto unified bottom window / state ─────────────────────

;; Responsive dock policy: shrink with terminal height (max 40% of rows),
;; never below one content row + borders, and never above preferred-height.
(define completion-height-ratio 0.4)
(define completion-min-height 3)

(define (completion-window-for w cs [settings default-settings])
  (define open? (and (completion-state-open? cs)
                     (pair? (completion-state-candidates cs))))
  (define cands (completion-state-candidates cs))
  (define count (length cands))
  (define idx (if (positive? count)
                  (max 0 (min (completion-state-index cs) (sub1 count)))
                  0))
  ;; Completion is a picker with selected-line faces: never show a window
  ;; cursor (and hide the terminal cursor while completion owns focus).
  (define w0 (window-set-show-cursor w #f))
  (define w1 (window-set-text w0 (string-join cands "\n")))
  (define w2 (window-set-point w1 (if (positive? count) idx 0) 0))
  (define w3 (window-set-top-line
              w2 (if open? (completion-state-scroll-start cs) 0)))
  (define w4 (window-set-left-column w3 0))
  (define w5 (window-set-visible w4 (and open? #t)))
  (define w6 (window-set-preferred-height
              w5 (completion-preferred-height cs settings)))
  (define line-faces (if open? (completion-line-faces cs) '()))
  (window-set-meta w6
                   (hash-set (hash-set (window-meta w6) 'completion cs)
                             'line-faces line-faces)))

(define (completion-default-window [settings default-settings])
  (completion-window-for
   (make-window 'completion 'completion
                #:text "" #:top-line 0 #:left-column 0
                #:visible? #f #:focusable? #t #:show-cursor? #f
                #:preferred-height 3
                #:borders '(up right down left)
                #:face 'window-border
                #:meta (hash))
   empty-completion-state
   settings))

(define (stack-completion stack)
  (define w (bottom-stack-ref stack 'completion))
  (define c (and w (hash-ref (window-meta w) 'completion #f)))
  (if (completion-state? c) c empty-completion-state))

(define (ui-state-completion st)
  (stack-completion (ui-state-stack st)))

;; Install the hidden default completion window into a fresh state.  Existing
;; stacks with a completion window are left untouched.
(define (ui-state-install-completion st)
  (define stack (ui-state-stack st))
  (if (bottom-stack-ref stack 'completion)
      st
      (ui-state-set-stack
       st
       (bottom-stack-add-layer
        stack
        (make-bottom-layer
         'completion-layer
         (list (completion-default-window (ui-state-settings st)))
         #:height-ratio completion-height-ratio
         #:min-height completion-min-height)
        #:position 'bottom))))

(define (ui-state-set-completion st cs)
  (unless (completion-state? cs)
    (error 'ui-state-set-completion "expected completion-state, got: ~s" cs))
  (define settings (ui-state-settings st))
  (define stack (ui-state-stack st))
  (define stack*
    (if (bottom-stack-ref stack 'completion)
        (bottom-stack-update-window
         stack 'completion
         (λ (w) (completion-window-for w cs settings)))
        (bottom-stack-add-layer
         stack
         (make-bottom-layer
          'completion-layer
          (list (completion-window-for
                 (completion-default-window settings) cs settings))
          #:height-ratio completion-height-ratio
          #:min-height completion-min-height)
         #:position 'bottom)))
  (ui-state-set-stack st stack*))

;; Build completion state from a core completion-result.  `candidates` keeps
;; the display strings used by existing UI/tests; the full candidate records
;; (with insert text) live in state meta for accept.
(define (completion-state-from-result old result line col)
  (define records (completion-result-candidates result))
  (define display (map candidate-display-text records))
  (define prefix (completion-result-prefix result))
  (define prefix-start (completion-result-replace-start result))
  (define open? (and (positive? (string-length prefix))
                     (pair? display)
                     (completion-has-other? display prefix)))
  (cond
    [(not open?) (completion-closed-state)]
    [else
     (define same-prefix?
       (and (completion-state? old)
            (equal? (completion-state-prefix old) prefix)))
     (define old-index (if same-prefix? (completion-state-index old) 0))
     (define old-scroll (if same-prefix? (completion-state-scroll-start old) 0))
     (define idx (max 0 (min old-index (sub1 (length display)))))
     (completion-state #t display idx prefix prefix-start line col
                       (max 0 old-scroll)
                       (hash 'result result
                             'result-candidates records))]))

;; ── controller-facing actions ─────────────────────────────────────────

(define (mode-completion-provider mode)
  (case mode
    [(shell) shell-completion-provider]
    [(repl) repl-completion-provider]
    [else empty-provider]))

(define (ui-completion-allowed? st mode)
  (define cs (app-settings-completion (ui-state-settings st)))
  (and (completion-settings-enabled? cs)
       (case mode
         [(shell) (completion-settings-shell-enabled? cs)]
         [(repl) #t]
         [else #f])))

(define (ui-completion-refresh st ctx)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (cond
    [(not (ui-completion-allowed? st mode))
     (ui-state-set-completion st (completion-closed-state))]
    [else
     (define p (input-view-cursor-point iv))
     (define line (point-line p))
     (define col (point-column p))
     (define line-text (input-view-line-text iv line))
     (define req
       (input-completion-request mode (input-view-text iv) line col line-text
                                 (ui-context-session ctx)))
     (define prefix (completion-request-prefix req))
     (cond
       ;; Empty prefix can never open completion; skip provider work on newline /
       ;; space / bare paren edits.
       [(string=? prefix "")
        (ui-state-set-completion st (completion-closed-state))]
       [else
        (define result
          (run-completion req (mode-completion-provider mode)))
        (define cs
          (completion-state-from-result (ui-state-completion st) result line col))
        (ui-state-set-completion st cs)])]))

(define (completion-pending-of cs)
  (and (completion-state? cs)
       (hash-ref (completion-state-meta cs) 'auto-pending #f)))

(define (ui-completion-auto-pending st)
  (define p (completion-pending-of (ui-state-completion st)))
  (if (completion-pending? p) p #f))

;; Hide the current menu and schedule a delayed auto-completion for the current
;; input snapshot (repl mode only).  Shell completion never opens on typing;
;; it is triggered explicitly by Tab.
(define (ui-completion-schedule-auto st ctx)
  (define iv (ui-state-input st))
  (define mode (input-view-mode iv))
  (define cset (app-settings-completion (ui-state-settings st)))
  (cond
    [(or (not (completion-settings-enabled? cset))
         (not (eq? mode 'repl))
         (not (completion-settings-repl-auto? cset)))
     (ui-state-set-completion st (completion-closed-state))]
    [else
     (define p (input-view-cursor-point iv))
     (define line (point-line p))
     (define col (point-column p))
     (define line-text (input-view-line-text iv line))
     (define req
       (input-completion-request mode (input-view-text iv) line col line-text
                                 (ui-context-session ctx)))
     (define prefix (completion-request-prefix req))
     (cond
       [(string=? prefix "")
        (ui-state-set-completion st (completion-closed-state))]
       [else
        (define token (list (input-view-text iv) line col prefix))
        (define pending
          (completion-pending token (completion-settings-delay-ms cset)))
        (define cs
          (completion-state #f '() 0 "" 0 0 0 0
                            (hash 'auto-pending pending)))
        (ui-state-set-completion st cs)])]))

;; Fire a delayed auto-completion only if `token` still matches the pending
;; input snapshot.  Returns the state unchanged on a stale timer event.
(define (ui-completion-auto-fire st ctx token)
  (define pending (ui-completion-auto-pending st))
  (cond
    [(not pending) st]
    [(not (equal? (completion-pending-token pending) token)) st]
    [else
     (define st0 (ui-state-set-completion st (completion-closed-state)))
     (ui-completion-refresh st0 ctx)]))

(define (ui-completion-open? st)
  (completion-state-open? (ui-state-completion st)))

(define (ui-completion-close st)
  (ui-state-set-completion st (completion-closed-state)))

(define (ui-completion-move st step)
  (define cs (ui-state-completion st))
  (define max-rows
    (completion-settings-max-rows
     (app-settings-completion (ui-state-settings st))))
  (define height
    (max 1 (min (length (completion-state-candidates cs)) max-rows)))
  (if (not (completion-state-open? cs))
      st
      (ui-state-set-completion st (completion-move-state cs step height))))

(define (ui-completion-accept st)
  (define cs (ui-state-completion st))
  (cond
    [(not (completion-state-open? cs)) st]
    [else
     (define cands (completion-state-candidates cs))
     (define idx (max 0 (min (completion-state-index cs)
                             (sub1 (length cands)))))
     (define records
       (hash-ref (completion-state-meta cs) 'result-candidates #f))
     (define st1 (ui-completion-close st))
     (define iv (ui-state-input st1))
     (define ed*
       (cond
         [(and records (pair? records))
          (define cand (list-ref records idx))
          (define insert (candidate-insert-text cand))
          (define line (completion-state-target-line cs))
          (define end-col (completion-state-target-col cs))
          (define start-col (completion-state-prefix-start cs))
          (define ed (input-view-editor iv))
          (define doc (editor-document ed))
          (define insert-lines (string-split insert "\n" #:trim? #f))
          (define-values (doc* _change)
            (document-replace doc line start-col line end-col insert))
          (define new-line (+ line (sub1 (length insert-lines))))
          (define new-col
            (if (= (length insert-lines) 1)
                (+ start-col (string-length insert))
                (string-length (last insert-lines))))
          (define ed0 (editor-set-document ed doc*))
          (editor-set-selections ed0 (selections-one (caret (make-point new-line new-col))))]
         [else
          (define cand (list-ref cands idx))
          (define prefix (completion-state-prefix cs))
          (define suffix
            (if (string-prefix? cand prefix)
                (substring cand (string-length prefix))
                ""))
          (if (string=? suffix "")
              (input-view-editor iv)
              (editor-insert (input-view-editor iv) suffix))]))
     (define st2 (ui-state-set-input st1 (input-view-set-editor iv ed*)))
     (ui-state-set-focus st2 'input)]))

(define (ui-completion-open-and-focus st ctx)
  (define st1 (ui-completion-refresh st ctx))
  (if (ui-completion-open? st1)
      (ui-state-set-focus st1 'completion)
      st1))

;; Completion owns navigation/accept/close keys while its window is open,
;; even when editing focus stays in the input area.
(define (ui-completion-key-command key mods)
  (define ctrl? (tui:mods-ctrl? mods))
  (define alt? (tui:mods-alt? mods))
  (cond
    [(and (not ctrl?) (not alt?))
     (case key
       [(up) 'completion-up]
       [(down) 'completion-down]
       [(tab) 'completion-next]
       [(enter) 'completion-accept]
       [(escape) 'completion-close]
       [else #f])]
    [(and ctrl? (not alt?) (char? key)
          (char=? (char-downcase key) #\g))
     'completion-close]
    [else #f]))
