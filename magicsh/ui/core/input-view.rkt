#lang racket

;;; magicsh/ui/core/input-view.rkt
;;;
;;; Public pure API for the live input view.
;;;
;;; The view mounts an unbounded editor document at a physical terminal anchor
;;; (anchor-row/anchor-col).  Coordinate layers are explicit:
;;;
;;;   doc-pos      : (line, char-column) in the editor document (unbounded)
;;;   visual-pos   : wrapped visual row + display column inside view content
;;;   screen-pos   : view-local screen coordinate (relative to input window)
;;;   terminal-pos : absolute 0-based physical terminal coordinate
;;;
;;; All queries are plain pure functions of immutable values; no terminal IO
;;; and no hidden state updates during rendering.

(require racket/list
         (only-in tui/base-char/screen/width char-width)
         "../../editor/model.rkt"
         "../../editor/state.rkt"
         "../../editor/commands.rkt"
         "../../editor/repl-scan.rkt"
         "../../editor/shell-scan.rkt"
         "../render/styled.rkt"
         "../render/geometry.rkt"
         "../render/viewport.rkt"
         "workspace.rkt"
         "../render/repl-theme.rkt"
         "../render/shell-theme.rkt"
         "../render/syntax-theme.rkt")

(provide
 ;; view state
 (struct-out input-view)
 make-input-view
 input-view-text input-view-line-text input-view-cursor-point input-view-selections
 input-view-primary-selection input-view-document-count
 input-view-terminal-size input-view-usable-rect
 input-view-window-rect input-view-available-size
 input-view-set-editor input-view-set-document input-view-set-text
 input-view-set-selections input-view-set-prompt-line
 input-view-set-mode input-view-set-anchor input-view-set-workspace
 input-view-resize input-view-set-reserve input-view-set-bottom-dock
 input-view-set-face-override input-view-reset

 ;; content / layout
 input-styled-lines
 (struct-out visual-point)
 (struct-out screen-point)
 (struct-out terminal-point)
 (struct-out input-layout)
 layout-input
 input-layout-lines input-layout-width input-layout-vrows
 input-layout-total-rows input-layout-drop input-layout-visible-vrows
 input-layout-visible-height input-layout-top-row
 input-layout-cursor-visual input-layout-cursor-screen
 input-layout-cursor-terminal input-layout-window-rect
 input-layout-line-offsets input-layout-line-vrow-counts
 input-layout-scroll-origin
 input-visible-range
 input-cursor-visual-pos input-cursor-screen-pos input-cursor-terminal-pos
 input-line-visible? input-line-terminal-origin
 input-doc-pos->visual-pos input-doc-pos->terminal-pos
 input-terminal-pos->screen-pos input-screen-pos->terminal-pos)

(struct input-view
  (editor            ; editor-state: unbounded logical document + selection
   prompt-line       ; styled-line: first-line prompt (also defines gutter width)
   mode              ; 'shell | 'repl
   locked?           ; #t: explicit locked repl mode
   workspace         ; workspace: terminal/usable/input-window rects
   anchor-row        ; physical terminal row where the live view is mounted
   anchor-col        ; physical terminal column of the live view origin
   face-override     ; #f | (role -> face|#f) syntax/theme override
   meta)             ; provenance / extension data
  #:transparent)

(define (input-view-terminal-size v)
  (workspace-terminal-size (input-view-workspace v)))
(define (input-view-usable-rect v)
  (workspace-usable-rect (input-view-workspace v)))
(define (input-view-window-rect v)
  (workspace-input-window-rect (input-view-workspace v)))
(define (input-view-available-size v)
  (workspace-available-size (input-view-workspace v)))
(define (input-view-text v)
  (editor-text (input-view-editor v)))
(define (input-view-line-text v line)
  (define doc (editor-document (input-view-editor v)))
  (if (and (exact-nonnegative-integer? line)
           (< line (document-line-count doc)))
      (doc-ref doc line)
      ""))
(define (input-view-cursor-point v)
  (selection-point (editor-primary (input-view-editor v))))
(define (input-view-selections v)
  (editor-selections (input-view-editor v)))
(define (input-view-primary-selection v)
  (editor-primary (input-view-editor v)))
(define (input-view-document-count v)
  (document-line-count (editor-document (input-view-editor v))))

(define (default-prompt-line mode)
  (styled-line-from-string
   (if (eq? mode 'repl) "magicsh(repl)> " "$ ")
   #f))

(define (input-view-set-prompt-line v line)
  (unless (styled-line? line)
    (error 'input-view-set-prompt-line "expected styled-line"))
  (struct-copy input-view v [prompt-line line]))

(define (make-input-view
         #:editor [editor (default-editor)]
         #:prompt-line [prompt-line (default-prompt-line 'shell)]
         #:mode [mode 'shell]
         #:locked? [locked? #f]
         #:rows [rows 24]
         #:cols [cols 80]
         #:reserve [reserve 0]
         #:workspace [ws #f]
         #:anchor-row [anchor-row 0]
         #:anchor-col [anchor-col 0]
         #:face-override [face-override #f]
         #:meta [meta (hash)])
  (unless (and (exact-positive-integer? rows) (exact-positive-integer? cols))
    (error 'make-input-view "rows/cols must be positive integers"))
  (unless (memq mode '(shell repl))
    (error 'make-input-view "mode must be shell or repl: ~s" mode))
  (unless (or (not locked?) (eq? mode 'repl))
    (error 'make-input-view "locked? requires repl mode"))
  (define workspace*
    (or ws
        (make-workspace rows cols #:reserve reserve)))
  (define tr (workspace-terminal-rows workspace*))
  (define tc (workspace-terminal-cols workspace*))
  (define ar (max 0 (min anchor-row (sub1 tr))))
  (define ac (max 0 (min anchor-col (sub1 tc))))
  (input-view editor prompt-line mode (and locked? #t)
              workspace* ar ac face-override meta))

;; ── immutable state updates ───────────────────────────────────────────

(define (input-view-set-editor v editor)
  (struct-copy input-view v [editor editor]))

(define (input-view-set-document v doc)
  (struct-copy input-view v [editor (editor-set-document (input-view-editor v) doc)]))

(define (input-view-set-text v text)
  (struct-copy input-view v [editor (editor-set-text (input-view-editor v) text)]))

(define (input-view-set-selections v ss)
  (struct-copy input-view v [editor (editor-set-selections (input-view-editor v) ss)]))

(define (input-view-set-mode v mode locked?)
  (unless (memq mode '(shell repl))
    (error 'input-view-set-mode "mode must be shell or repl: ~s" mode))
  (unless (or (not locked?) (eq? mode 'repl))
    (error 'input-view-set-mode "locked? requires repl mode"))
  (struct-copy input-view v
               [mode mode]
               [locked? (and locked? #t)]))

(define (input-view-set-anchor v row col)
  (define tr (workspace-terminal-rows (input-view-workspace v)))
  (define tc (workspace-terminal-cols (input-view-workspace v)))
  (struct-copy input-view v
               [anchor-row (max 0 (min row (sub1 tr)))]
               [anchor-col (max 0 (min col (sub1 tc)))]))

(define (input-view-set-workspace v ws)
  (struct-copy input-view v [workspace ws]))

(define (input-view-resize v rows cols)
  (define ws (input-view-workspace v))
  (define reserve (min (workspace-reserve ws) (sub1 rows)))
  (define ws* (make-workspace rows cols #:reserve reserve))
  (define v* (struct-copy input-view v [workspace ws*]))
  (define tr (workspace-terminal-rows ws*))
  (define tc (workspace-terminal-cols ws*))
  (struct-copy input-view v*
               [anchor-row (max 0 (min (input-view-anchor-row v) (sub1 tr)))]
               [anchor-col (max 0 (min (input-view-anchor-col v) (sub1 tc)))]))

(define (input-view-set-reserve v reserve)
  (define-values (rows cols) (input-view-terminal-size v))
  (define ws* (make-workspace rows cols #:reserve reserve))
  (input-view-set-workspace v ws*))

;; Reserve bottom rows for a sibling dock window (e.g. completion document).
;; The input window shrinks upward; it never sits under/behind the dock.
(define (input-view-set-bottom-dock v dock-height)
  (define ws* (workspace-with-bottom-dock (input-view-workspace v) dock-height))
  (input-view-set-workspace v ws*))

(define (input-view-set-face-override v override)
  (struct-copy input-view v [face-override override]))

(define (input-view-reset v)
  (define ed (editor-reset-empty (input-view-editor v)))
  (struct-copy input-view v [editor ed]))

;; ── styled content ────────────────────────────────────────────────────

(define (styled-line-display-width line)
  (for/sum ([ch (in-string (styled-line-text line))])
    (char-width ch)))

(define (prompt-display-width v)
  (styled-line-display-width (input-view-prompt-line v)))

;; Derived values are memoized per immutable input-view value with ephemeron
;; tables: a new view (struct-copy) gets a fresh entry, while repeated layout /
;; render calls on the same state reuse the scanned faces and layout.  These
;; caches are observationally transparent (the API remains a pure function of
;; the immutable view value); old views are collected normally even though the
;; cached layout references them.

;; Join a styled prefix (prompt or gutter) with one content line and its
;; optional face vector, building the combined styled-line directly instead of
;; allocating an intermediate styled-line per source line.
(define (join-styled-line prefix text faces)
  (define ptext (styled-line-text prefix))
  (define pfaces (styled-line-faces prefix))
  (define n1 (string-length ptext))
  (define n2 (string-length text))
  (define combined
    (cond
      [(and (not pfaces) (not faces)) #f]
      [else
       (define v (make-vector (+ n1 n2) #f))
       (when pfaces
         (for ([i (in-range n1)])
           (vector-set! v i (vector-ref pfaces i))))
       (when faces
         (for ([i (in-range n2)])
           (vector-set! v (+ n1 i) (vector-ref faces i))))
       v]))
  (styled-line (string-append ptext text) combined))

(define (lines->styled-vector lines prompt face-lines gutter-width)
  (define gutter (styled-line-from-string (make-string gutter-width #\space) #f))
  (for/vector ([line (in-list lines)] [i (in-naturals)])
    (define faces (and (< i (vector-length face-lines))
                       (vector-ref face-lines i)))
    (if (= i 0)
        (join-styled-line prompt line faces)
        (join-styled-line gutter line faces))))

(define styled-lines-cache (make-ephemeron-hasheq))

(define (input-styled-lines v)
  (or (hash-ref styled-lines-cache v #f)
      (let ([result (compute-input-styled-lines v)])
        (hash-set! styled-lines-cache v result)
        result)))

(define (compute-input-styled-lines v)
  (define ed (input-view-editor v))
  (define doc (editor-document ed))
  (define lines (document-lines doc))
  (define prompt (input-view-prompt-line v))
  (define text (lines->string lines))
  (define mode (input-view-mode v))
  (define sel (editor-primary ed))
  (define p (selection-point sel))
  (define cursor (cons (point-line p) (point-column p)))
  (define override (input-view-face-override v))
  (define face-lines
    (parameterize ([current-role->face-override override])
      (if (eq? mode 'repl)
          (repl-scan->face-lines (scan-repl-text text) cursor)
          (shell-scan->face-lines (scan-shell-text text) cursor))))
  (lines->styled-vector lines prompt face-lines (prompt-display-width v)))

;; ── explicit coordinate values ────────────────────────────────────────

(struct visual-point (row col) #:transparent)
(struct screen-point (row col) #:transparent)
(struct terminal-point (row col) #:transparent)

;; Layout state is deliberately split into four groups:
;;   content : lines / width / vrows / total visual rows
;;   viewport: drop / visible-vrows / visible-height
;;   placement: top-row / window-rect / scroll-origin
;;   cursor   : visual, screen-local and physical terminal positions
;;
;; scroll-origin = top-row - drop is the physical stream origin of the visible
;; window.  When editing moves it upward, the host MUST scroll the physical
;; terminal by the delta so rows leaving the top enter scrollback.
(struct input-layout
  (view
   lines                  ; vectorof styled-line (prompt/gutter prefixed)
   width                  ; display width available to input content
   vrows                  ; vectorof vrow (all wrapped visual rows)
   total-rows             ; total visual rows in the whole document
   drop                   ; visual rows scrolled off the top of the viewport
   visible-vrows          ; vectorof vrow currently visible
   visible-height         ; number of visible visual rows
   top-row                ; physical row of first visible visual row
   scroll-origin          ; top-row - drop: physical stream origin
   cursor-visual          ; visual-point in all-content coordinates
   cursor-screen          ; screen-point relative to input-window rect
   cursor-terminal        ; terminal-point absolute physical coordinate
   window-rect            ; input-window rect in terminal coordinates
   line-offsets           ; vector: logical line -> first visual row index
   line-vrow-counts       ; vector: logical line -> number of visual rows
   cursor-line            ; logical cursor line
   cursor-char-col)       ; char column within logical line (input text only)
  #:transparent)

(define (input-content-width v)
  (define-values (_rows cols) (input-view-terminal-size v))
  (define win (input-view-window-rect v))
  (define anchor-col (input-view-anchor-col v))
  (max 1 (min (rect-w win)
              (- cols anchor-col))))

;; Character-index prefix inserted before a logical line: the real prompt on
;; line 0, and a blank gutter of the prompt's display width on continuation
;; lines so their first character aligns with line 0's first input character.
(define (prompt-char-prefix v line)
  (if (= line 0)
      (styled-line-length (input-view-prompt-line v))
      (prompt-display-width v)))

(define (input-cursor-char-column v lines)
  (define ed (input-view-editor v))
  (define p (selection-point (editor-primary ed)))
  (define line (point-line p))
  (define col (point-column p))
  (define prompt-len (prompt-char-prefix v line))
  (define len (styled-line-length (vector-ref lines line)))
  (values line (min (+ prompt-len col) len)))

(define (build-content-vrows v lines width)
  (define-values (cursor-line cursor-char-col)
    (input-cursor-char-column v lines))
  (define-values (cr-row cr-col)
    (line-cursor-position (styled-line-text (vector-ref lines cursor-line))
                          width cursor-char-col))
  (define line-vrows-list
    (for/list ([line (in-vector lines)] [i (in-naturals)])
      (define segs (wrap-segments (styled-line-text line) width))
      (define vr (for/list ([s (in-list segs)])
                   (vrow i (car s) (cdr s))))
      (define vr* (if (and (= i cursor-line) (>= cr-row (length vr)))
                      (append vr (list (vrow i width width)))
                      vr))
      vr*))
  (define line-offsets
    (let loop ([ls line-vrows-list] [off 0] [acc '()])
      (if (null? ls)
          (list->vector (reverse (cons off acc)))
          (loop (cdr ls) (+ off (length (car ls))) (cons off acc)))))
  (define line-counts
    (list->vector (map length line-vrows-list)))
  (define all (append* line-vrows-list))
  (define cursor-abs-row (+ (vector-ref line-offsets cursor-line) cr-row))
  (values all cursor-abs-row cr-col
          line-offsets line-counts cursor-line cursor-char-col))

;; Choose the visible tail window of all visual rows.  The viewport always
;; keeps the last `max-height` visual rows visible (cursor-tail viewport).
(define (viewport-window all max-height)
  (define total (length all))
  (define drop (max 0 (- total max-height)))
  (define visible (if (> total max-height)
                      (list-tail all drop)
                      all))
  (values total drop visible (length visible)))

;; Physical placement of the visible window inside the input-window rect.
(define (physical-placement win anchor-row anchor-col
                              cursor-abs-row cursor-col drop visible-height)
  (define win-y (rect-y win))
  (define win-x (rect-x win))
  (define win-bottom (rect-bottom win))
  ;; Content starts at anchor-row and shifts up only to stay inside the
  ;; window bottom; cursor coordinates are relative to the current window.
  (define top-row (max win-y (min anchor-row (- win-bottom visible-height))))
  (define local-row (- cursor-abs-row drop))
  (values top-row
          (- top-row drop)                         ; scroll-origin
          (+ (- top-row win-y) local-row)          ; cursor-screen row
          (+ (- anchor-col win-x) cursor-col)      ; cursor-screen col
          (+ top-row local-row)                    ; cursor-terminal row
          (+ anchor-col cursor-col)))              ; cursor-terminal col

(define layout-cache (make-ephemeron-hasheq))

(define (layout-input v)
  (or (hash-ref layout-cache v #f)
      (let ([result (compute-layout-input v)])
        (hash-set! layout-cache v result)
        result)))

(define (compute-layout-input v)
  (define ws (input-view-workspace v))
  (define win (workspace-input-window-rect ws))
  (define lines (input-styled-lines v))
  (define width (input-content-width v))
  (define-values (all cursor-abs-row cursor-col offsets counts cursor-line cursor-char-col)
    (build-content-vrows v lines width))
  (define-values (total drop visible visible-height)
    (viewport-window all (max 1 (rect-h win))))
  (define-values (top-row scroll-origin
                  screen-row screen-col terminal-row terminal-col)
    (physical-placement win
                        (input-view-anchor-row v)
                        (input-view-anchor-col v)
                        cursor-abs-row cursor-col drop visible-height))
  (input-layout v lines width (list->vector all) total drop
                (list->vector visible) visible-height top-row
                scroll-origin
                (visual-point cursor-abs-row cursor-col)
                (screen-point screen-row screen-col)
                (terminal-point terminal-row terminal-col)
                win offsets counts cursor-line cursor-char-col))

(define (input-visible-range layout)
  (define drop (input-layout-drop layout))
  (define h (input-layout-visible-height layout))
  (values drop (+ drop h)))

(define (input-cursor-visual-pos v [layout #f])
  (input-layout-cursor-visual (or layout (layout-input v))))

(define (input-cursor-screen-pos v [layout #f])
  (input-layout-cursor-screen (or layout (layout-input v))))

(define (input-cursor-terminal-pos v [layout #f])
  (input-layout-cursor-terminal (or layout (layout-input v))))

;; Visual row index of the first wrapped row for a logical doc line.
(define (line-first-visual-row layout line)
  (define offsets (input-layout-line-offsets layout))
  (and (>= line 0) (< line (sub1 (vector-length offsets)))
       (vector-ref offsets line)))

(define (input-line-visible? v line [layout #f])
  (define l (or layout (layout-input v)))
  (define first (line-first-visual-row l line))
  (and first
       (let-values ([(start end) (input-visible-range l)])
         (and (>= first start) (< first end)))))

;; Physical terminal (x y) of the start of a logical input line, or #f when
;; the line is currently scrolled out of the visible input window.
(define (input-line-terminal-origin v line [layout #f])
  (define l (or layout (layout-input v)))
  (define first (line-first-visual-row l line))
  (and first
       (let-values ([(start end) (input-visible-range l)])
         (and (>= first start) (< first end)
              (terminal-point (+ (input-layout-top-row l) (- first start))
                              (input-view-anchor-col v))))))

;; Convert a document point to wrapped visual coordinates and terminal coords.
(define (input-doc-pos->visual-pos v point [layout #f])
  (define l (or layout (layout-input v)))
  (define lines (input-layout-lines l))
  (define width (input-layout-width l))
  (define line (max 0 (min (point-line point) (sub1 (vector-length lines)))))
  (define text (styled-line-text (vector-ref lines line)))
  (define char-col
    (+ (prompt-char-prefix v line)
       (max 0 (min (point-column point)
                   (max 0 (- (string-length text)
                             (prompt-char-prefix v line)))))))
  (define-values (r c) (line-cursor-position text width char-col))
  (define base (vector-ref (input-layout-line-offsets l) line))
  (visual-point (+ base r) c))

(define (input-doc-pos->terminal-pos v point [layout #f])
  (define l (or layout (layout-input v)))
  (define vp (input-doc-pos->visual-pos v point l))
  (define drop (input-layout-drop l))
  (terminal-point
   (+ (input-layout-top-row l) (- (visual-point-row vp) drop))
   (+ (input-view-anchor-col v) (visual-point-col vp))))

(define (input-terminal-pos->screen-pos v tp)
  (define win (input-view-window-rect v))
  (screen-point (- (terminal-point-row tp) (rect-y win))
                (- (terminal-point-col tp) (rect-x win))))

(define (input-screen-pos->terminal-pos v sp)
  (define win (input-view-window-rect v))
  (terminal-point (+ (screen-point-row sp) (rect-y win))
                  (+ (screen-point-col sp) (rect-x win))))
