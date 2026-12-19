#lang racket

;;; rebuild/magicsh/ui/syntax-theme.rkt - semantic input theme: roles -> faces (pure)
;;;
;;; Design follows edit-tui/config/theme.rkt + plugins/color-common.rkt:
;;; scanners produce semantic role layers, this module maps each layer to a
;;; face, and renders compose them in fixed order:
;;;
;;;   bracket depth background -> word color foreground -> syntax foreground
;;;
;;; Cursor bracket pair uses bracket-depth-N-match; cursor's current word is
;;; left without word-color (suppressed) so the caret word stays readable.

(require racket/list
         "../editor/highlight/bracket-roles.rkt"
         "../editor/highlight/word-color.rkt"
         "styled.rkt")

(provide
 compose-input-face
 bracket-role->face
 syntax-role->face
 word-role->face
 input-role->face
 word-range-at
 cursor-word-range
 scan-layers->face-lines
 current-role->face-override)

;; ── bracket palette (same low-saturation 8-depth palette as edit-tui) ──

(define (rgb-lighten c amount)
  (define (lift v)
    (inexact->exact
     (round (max 0 (min 255 (+ v (* (- 255 v) amount)))))))
  (rgb (lift (rgb-r c)) (lift (rgb-g c)) (lift (rgb-b c))))

(define bracket-base-colors
  '((36 40 58) (28 47 49) (48 46 30) (30 49 40)
    (42 34 58) (34 44 58) (38 48 34) (44 38 54)))

(define bracket-role->face-table
  (let ([h (make-hash)])
    (for ([i (in-range bracket-color-count)]
          [base (in-list bracket-base-colors)])
      (define bg (apply rgb base))
      (hash-set! h (bracket-depth-role i) (face #f bg '()))
      (hash-set! h (bracket-bracket-role i)
                 (face (rgb-lighten bg 0.55) bg '()))
      (hash-set! h (bracket-match-role-of (bracket-bracket-role i))
                 (face (rgb-lighten bg 0.90) bg '(bold))))
    h))

(define (bracket-role->face role)
  (and role (hash-ref bracket-role->face-table role #f)))

;; ── syntax palette ────────────────────────────────────────────────────

(define syntax-role->face-table
  (hash
   'syntax-comment           (face (rgb 120 120 130) #f '(italic))
   'syntax-string            (face (rgb 190 220 140) #f '())
   'syntax-number            (face (rgb 200 170 240) #f '())
   'syntax-keyword           (face (rgb 230 150 180) #f '())
   'syntax-keyword-def       (face (rgb 120 180 240) #f '())
   'syntax-keyword-control   (face (rgb 230 150 180) #f '())
   'syntax-keyword-macro     (face (rgb 190 150 240) #f '())
   'syntax-keyword-binding   (face (rgb 235 190 110) #f '())
   'syntax-keyword-module    (face (rgb 120 200 200) #f '())
   'syntax-variable          (face (rgb 150 196 236) #f '())
   'syntax-operator          (face (rgb 166 182 236) #f '())
   'syntax-type              (face (rgb 120 180 240) #f '())
   'syntax-preprocessor      (face (rgb 190 150 240) #f '())
   'syntax-function          (face (rgb 190 220 140) #f '())
   'syntax-constant          (face (rgb 235 190 110) #f '())))

(define (syntax-role->face role)
  (and role (hash-ref syntax-role->face-table role #f)))

;; ── same-word palette (12 pastel colors from edit-tui) ───────────────

(define word-palette
  '((230 194 158) (216 204 152) (184 210 160) (162 212 172)
    (152 214 202) (142 206 226) (150 196 236) (166 182 236)
    (196 172 234) (206 172 226) (188 178 214) (178 198 214)))

(define word-role->face-table
  (for/hash ([i (in-range word-color-count)]
             [c (in-list word-palette)])
    (values (string->symbol (format "word-color-~a" i))
            (face (apply rgb c) #f '()))))

(define (word-role->face role)
  (and role (hash-ref word-role->face-table role #f)))

;; ── dispatch / composition ────────────────────────────────────────────

;; Optional display-profile theme hook: returns face|#f for a role.  When #f is
;; returned the built-in scanner palette below is used.
(define current-role->face-override (make-parameter #f))

(define (input-role->face role)
  (cond
    [(not role) #f]
    [else
     (define ov (current-role->face-override))
     (or (and ov (ov role))
         (cond
           [(bracket-role? role) (bracket-role->face role)]
           [(word-role? role) (word-role->face role)]
           [else (syntax-role->face role)]))]))

(define (bracket-role? role)
  (and role
       (let ([s (symbol->string role)])
         (and (string-prefix? s "bracket-depth-") #t))))

;; Layered face for one character: bracket (bg/glyph/match) then word then
;; syntax.  Any layer may be #f.
(define (compose-input-face bracket-role word-role syntax-role)
  ;; Go through input-role->face so a display-profile theme override applies
  ;; to every layer (bracket background, word color, syntax foreground).
  (compose-face
   (compose-face (input-role->face bracket-role)
                 (input-role->face word-role))
   (input-role->face syntax-role)))

;; ── cursor helpers ────────────────────────────────────────────────────

;; Contiguous same-word-color range containing col (or col-1), for suppressing
;; word color at the caret exactly like edit-tui/plugins/color-common.rkt.
(define (word-range-at word-roles line col)
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (vector-length word-roles)))
     #f]
    [else
     (define roles (vector-ref word-roles line))
     (define n (vector-length roles))
     (define idx
       (cond
         [(and (< col n) (vector-ref roles col)) col]
         [(and (> col 0) (<= col n) (vector-ref roles (sub1 col))) (sub1 col)]
         [else #f]))
     (cond
       [(not idx) #f]
       [else
        (define role (vector-ref roles idx))
        (define start
          (let loop ([i idx])
            (if (and (> i 0) (equal? (vector-ref roles (sub1 i)) role))
                (loop (sub1 i))
                i)))
        (define end
          (let loop ([i (add1 idx)])
            (if (and (< i n) (equal? (vector-ref roles i) role))
                (loop (add1 i))
                i)))
        (cons start end)])]))

(define (cursor-word-range word-roles cursor)
  (and cursor
       (let ([range (word-range-at word-roles (car cursor) (cdr cursor))])
         (and range (cons (car cursor) range)))))

;; Compose per-line face vectors from scanner role layers.
;;   bracket-lines : matched bracket roles (line -> vector role|#f)
;;   syntax-lines  : syntax roles
;;   word-lines    : word-color roles
;;   cursor        : (line . col) | #f, used to suppress caret word color
;; Returns vector of (vector face|#f) | #f (all-default lines stay #f so the
;; renderer can keep them as plain text).
(define (scan-layers->face-lines bracket-lines syntax-lines word-lines cursor)
  (define suppress (cursor-word-range word-lines cursor))
  (define sl (and suppress (car suppress)))
  (define sr (and suppress (cdr suppress)))
  (define (line-faces bracket-line syntax-line word-line line-no)
    (define nb (if bracket-line (vector-length bracket-line) 0))
    (define ns (if syntax-line (vector-length syntax-line) 0))
    (define nw (if word-line (vector-length word-line) 0))
    (define n (max nb ns nw))
    (define faces
      (for/vector ([i (in-range n)])
        (define br (and (< i nb) (vector-ref bracket-line i)))
        (define sr* (and (< i ns) (vector-ref syntax-line i)))
        (define suppressed?
          (and sl (= sl line-no) sr
               (>= i (car sr)) (< i (cdr sr))))
        (define wr (and (< i nw) (not suppressed?)
                        (vector-ref word-line i)))
        (compose-input-face br wr sr*)))
    (if (for/and ([f (in-vector faces)]) (not f))
        #f
        faces))
  (for/vector ([b (in-vector bracket-lines)]
               [s (in-vector syntax-lines)]
               [w (in-vector word-lines)]
               [ln (in-naturals)])
    (line-faces b s w ln)))
