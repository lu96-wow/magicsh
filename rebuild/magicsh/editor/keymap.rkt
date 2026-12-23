#lang racket

;;; rebuild/magicsh/editor/keymap.rkt - declarative editor key bindings and layered keymaps
;;;
;;; Two keymap shapes:
;;;
;;;   keymap         flat table: (key . mods) -> command
;;;   layered-keymap named layers: layer-name -> keymap
;;;
;;; Input modes are modeled as layered lookup (inspired by edit-tui's
;;; command tables / scope stacks):
;;;
;;;   shell input : shell -> editor -> global
;;;   repl input  : repl  -> editor -> global
;;;   no mode     : editor -> global
;;;
;;; More specific layers shadow less specific ones; unbound keys fall through.
;;; A caller may also pass an explicit layer list to layered-keymap-ref.
;;; Bindings are ordinary key-binding values, so config can add/override them
;;; per layer with plain data.  C-/M- combinations are first-class chords; a
;;; string spec like "C-M-x", "M-b", "S-left", "tab" is parsed to key + mods.

(require racket/list
         racket/string
         (only-in tui
                  mods no-mods mods-ctrl? mods-alt? mods-shift?)
         "command.rkt")

(provide
 (struct-out key-binding) binding binding* parse-key-spec
 ctrl-mods alt-mods ctrl-alt-mods shift-mods
 normalize-key chord-key
 make-keymap keymap? compile-keymap keymap-bind keymap-ref keymap-unbind
 keymap+
 (struct-out layered-keymap)
 make-layered-keymap layered-keymap? layered-keymap-from-pairs
 layered-keymap-bind layered-keymap-unbind
 layered-keymap-set-layer layered-keymap-layer
 layered-keymap-ref keymap-lookup keymap-layer-order
 layered-keymap-overlay
 keymap-any?)

;; ── modifiers / chords ────────────────────────────────────────────────

(define ctrl-mods (mods #t #f #f))
(define alt-mods (mods #f #t #f))
(define ctrl-alt-mods (mods #t #t #f))
(define shift-mods (mods #f #f #t))

(define (normalize-key key mods)
  ;; Ctrl+letter chords normalize lowercase to uppercase so C-x == C-X.
  (if (and (char? key)
           (mods-ctrl? mods)
           (char-alphabetic? key)
           (char-lower-case? key))
      (char-upcase key)
      key))

(define (chord-key key mods)
  (list (normalize-key key mods)
        (mods-ctrl? mods)
        (mods-alt? mods)
        (mods-shift? mods)))

(define (mods-of ctrl? alt? shift?)
  (mods ctrl? alt? shift?))

;; Parse a string key spec into key + tui mods:
;;   "C-t" "M-b" "C-M-x" "S-left" "C-M-S-pagedown" "tab" "enter" "a" "中"
;; Modifier letters are case-insensitive: C/c = Ctrl, M/m/A/a = Meta/Alt,
;; S/s = Shift.  Named keys are symbols; single characters stay chars.
(define (normalize-key-name s)
  (define lower (string-downcase s))
  (cond
    [(member lower '("enter" "return" "ret")) 'enter]
    [(member lower '("esc" "escape")) 'escape]
    [(member lower '("tab")) 'tab]
    [(member lower '("backtab" "shift-tab")) 'backtab]
    [(member lower '("space")) #\space]
    [(member lower '("backspace" "bs")) 'backspace]
    [(member lower '("delete" "del")) 'del]
    [(member lower '("insert" "ins")) 'insert]
    [(member lower '("left")) 'left]
    [(member lower '("right")) 'right]
    [(member lower '("up")) 'up]
    [(member lower '("down")) 'down]
    [(member lower '("home")) 'home]
    [(member lower '("end")) 'end]
    [(member lower '("pageup" "pgup")) 'pageup]
    [(member lower '("pagedown" "pgdn")) 'pagedown]
    [else
     (if (= 1 (string-length s))
         (string-ref s 0)
         (string->symbol lower))]))

(define (parse-key-spec spec)
  (unless (string? spec)
    (error 'parse-key-spec "expected key spec string, got: ~a" spec))
  (define n (string-length spec))
  (define (prefix-mod i)
    (and (< (+ i 1) n)
         (char=? (string-ref spec (+ i 1)) #\-)
         (let ([c (char-downcase (string-ref spec i))])
           (case c
             [(#\c) 'ctrl]
             [(#\m #\a) 'alt]
             [(#\s) 'shift]
             [else #f]))))
  (let loop ([i 0] [ctrl? #f] [alt? #f] [shift? #f])
    (define m (prefix-mod i))
    (cond
      [m
       (case m
         [(ctrl) (loop (+ i 2) #t alt? shift?)]
         [(alt) (loop (+ i 2) ctrl? #t shift?)]
         [(shift) (loop (+ i 2) ctrl? alt? #t)])]
      [(= i n)
       (error 'parse-key-spec "missing key in spec: ~a" spec)]
      [else
       (define rest (substring spec i))
       (values (normalize-key-name rest)
               (mods-of ctrl? alt? shift?))])))

;; ── flat keymap ───────────────────────────────────────────────────────

(struct key-binding (key mods command) #:transparent)

;; (binding key mods command) — original form.
;; (binding "C-M-x" command) — string spec form.
(define (binding key mods-or-command [command #f])
  (cond
    [(string? key)
     (define-values (k m) (parse-key-spec key))
     (key-binding k m (if command command mods-or-command))]
    [else
     (key-binding key mods-or-command command)]))

;; Explicit alias for string-spec bindings.
(define (binding* spec command)
  (binding spec command))

(struct keymap (table) #:transparent)

(define (make-keymap) (keymap (hash)))

(define (coerce-command cmd)
  (cond
    [(command? cmd) cmd]
    [(procedure? cmd) (make-command 'lambda cmd)]
    [else (error 'coerce-command "expected command or procedure: ~a" cmd)]))

(define (compile-keymap bindings)
  (for/fold ([km (make-keymap)]) ([b (in-list bindings)])
    (unless (key-binding? b)
      (error 'compile-keymap "expected key-binding, got: ~a" b))
    (keymap-bind km (key-binding-key b) (key-binding-mods b)
                 (key-binding-command b))))

(define (keymap-bind km key mods cmd)
  (keymap (hash-set (keymap-table km)
                    (chord-key key mods)
                    (coerce-command cmd))))

(define (keymap-unbind km key mods)
  (keymap (hash-remove (keymap-table km) (chord-key key mods))))

(define (flat-keymap-ref km key mods)
  (hash-ref (keymap-table km) (chord-key key mods) #f))

;; Accepts either a flat keymap or a layered keymap (default layer order
;; editor -> global, or pass mode/layer list as optional argument).
(define (keymap-ref km key mods [mode-or-layers #f])
  (cond
    [(layered-keymap? km) (layered-keymap-ref km key mods mode-or-layers)]
    [(keymap? km) (flat-keymap-ref km key mods)]
    [else (error 'keymap-ref "not a keymap: ~a" km)]))

(define (keymap+ . kms)
  (keymap (for/fold ([table (hash)]) ([km (in-list kms)])
            (for/fold ([t table])
                      ([(chord cmd) (in-hash (keymap-table km))])
              (hash-set t chord cmd)))))

;; ── layered keymap ────────────────────────────────────────────────────

(struct layered-keymap (layers) #:transparent)
;; layers : hash symbol -> keymap

(define (keymap-any? x) (or (keymap? x) (layered-keymap? x)))

(define (make-layered-keymap [layers (hash)])
  (unless (hash? layers)
    (error 'make-layered-keymap "expected hash of layer-name -> keymap"))
  (define checked
    (for/hash ([(name km) (in-hash layers)])
      (unless (and (symbol? name) (keymap? km))
        (error 'make-layered-keymap "invalid layer ~a -> ~a" name km))
      (values name km)))
  (layered-keymap checked))

(define (layered-keymap-from-pairs pairs)
  (make-layered-keymap (for/hash ([p (in-list pairs)]) (values (car p) (cdr p)))))

;; Default fallback chain for a mode/layer argument:
;;   #f            -> editor -> global
;;   'shell/'repl  -> mode -> editor -> global
;;   any symbol    -> that layer -> editor -> global
;;   list          -> explicit ordered list of layers (most specific first)
(define (keymap-layer-order mode-or-layers)
  (cond
    [(list? mode-or-layers) mode-or-layers]
    [mode-or-layers (list mode-or-layers 'editor 'global)]
    [else '(editor global)]))

(define (layered-keymap-set-layer km layer keymap*)
  (unless (and (symbol? layer) (keymap? keymap*))
    (error 'layered-keymap-set-layer "expected symbol layer and keymap"))
  (layered-keymap (hash-set (layered-keymap-layers km) layer keymap*)))

(define (layered-keymap-layer km layer)
  (hash-ref (layered-keymap-layers km) layer make-keymap))

(define (layered-keymap-bind km layer key mods cmd)
  (layered-keymap-set-layer
   km layer
   (keymap-bind (layered-keymap-layer km layer) key mods cmd)))

(define (layered-keymap-unbind km layer key mods)
  (layered-keymap-set-layer
   km layer
   (keymap-unbind (layered-keymap-layer km layer) key mods)))

;; top layers shadow bottom layers per key; tables themselves are merged.
(define (layered-keymap-overlay base overlay)
  (layered-keymap
   (for/fold ([layers (layered-keymap-layers base)])
             ([(name km) (in-hash (layered-keymap-layers overlay))])
     (hash-set layers name
               (if (hash-has-key? layers name)
                   (keymap+ (hash-ref layers name) km)
                   km)))))

(define (layered-keymap-ref km key mods [mode-or-layers #f])
  (let loop ([names (keymap-layer-order mode-or-layers)])
    (cond
      [(null? names) #f]
      [else
       (define layer-km (hash-ref (layered-keymap-layers km) (car names) #f))
       (define cmd (and layer-km (flat-keymap-ref layer-km key mods)))
       (if cmd cmd (loop (cdr names)))])))

;; Uniform lookup for either flat or layered keymaps.
(define (keymap-lookup km key mods [mode-or-layers #f])
  (keymap-ref km key mods mode-or-layers))
