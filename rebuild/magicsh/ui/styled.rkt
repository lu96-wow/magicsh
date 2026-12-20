#lang racket

;;; rebuild/magicsh/ui/styled.rkt - styled logical lines (text + parallel face attribute track)
;;;
;;; Responsibility:
;;;   * face = semantic display attributes (role/colors), no ANSI bytes
;;;   * styled-line = immutable string + optional per-character face vector
;;;   * faces #f means "all default" (lazy: no vector allocated)
;;;   * character coordinates match text.rkt; display columns are computed only
;;;     when projecting into a viewport/screen.
;;;
;;; This model is used by magicsh's input-time UI (live input/prompt/panels),
;;; not by shell command output (which remains a raw zsh-style stream).

(require racket/string)

(provide
 (struct-out face) make-face compose-face face-empty
 (struct-out rgb)
 (struct-out styled-line)
 styled-line-from-string styled-line-empty
 styled-line-length
 styled-line-char styled-line-face
 styled-line->string
 styled-line-substring styled-line-append styled-line-fill
 styled-line-map-faces
 string->styled-lines styled-lines->string)

(struct rgb (r g b) #:transparent)

;; face: fg/bg are #f | color symbol | exact integer (256-color index) | rgb
;; attrs is a list of symbols: bold dim italic underline reverse
(struct face (fg bg attrs) #:transparent)

(define face-empty (face #f #f '()))

(define (make-face #:fg [fg #f] #:bg [bg #f] #:attrs [attrs '()])
  (unless (and (list? attrs) (andmap symbol? attrs))
    (error 'make-face "attrs must be a list of symbols"))
  (face fg bg attrs))

;; Layer composition: non-#f components of `new` override `old`; attrs union.
;; This mirrors edit-tui/core/face/model.rkt: bracket background stays put
;; while word/syntax foreground layers compose on top of it.
(define (compose-face old new)
  (cond
    [(not new) old]
    [(not old) new]
    [(eq? old new) old]
    [else
     (define old-attrs (face-attrs old))
     (define new-attrs (face-attrs new))
     (define attrs
       (cond
         [(null? old-attrs) new-attrs]
         [(null? new-attrs) old-attrs]
         [(equal? old-attrs new-attrs) old-attrs]
         [else (remove-duplicates (append old-attrs new-attrs))]))
     (face (or (face-fg new) (face-fg old))
           (or (face-bg new) (face-bg old))
           attrs)]))

(struct styled-line (text faces) #:transparent)

(define (styled-line* text faces)
  (unless (string? text) (error 'styled-line "text must be string"))
  (when faces
    (unless (and (vector? faces) (= (vector-length faces) (string-length text)))
      (error 'styled-line "faces vector length must match text length")))
  (styled-line text faces))

(define (styled-line-from-string s [default-face #f])
  (unless (string? s) (error 'styled-line-from-string "expected string"))
  (styled-line* s
                (and default-face
                     (make-vector (string-length s) default-face))))

(define (styled-line-empty) (styled-line "" #f))

(define (styled-line-length l) (string-length (styled-line-text l)))
(define (styled-line-char l i) (string-ref (styled-line-text l) i))

(define (styled-line-face l i)
  (define fs (styled-line-faces l))
  (if fs (vector-ref fs i) #f))

(define (styled-line->string l) (styled-line-text l))

(define (styled-line-substring l start end)
  (define text (styled-line-text l))
  (define fs (styled-line-faces l))
  (styled-line* (substring text start end)
                (and fs (vector-copy fs start end))))

(define (styled-line-append a b)
  (define ta (styled-line-text a))
  (define tb (styled-line-text b))
  (define fa (styled-line-faces a))
  (define fb (styled-line-faces b))
  (if (and (not fa) (not fb))
      (styled-line* (string-append ta tb) #f)
      (let ([v (make-vector (+ (string-length ta) (string-length tb)) #f)])
        (when fa
          (for ([i (in-range (string-length ta))])
            (vector-set! v i (vector-ref fa i))))
        (when fb
          (for ([i (in-range (string-length tb))])
            (vector-set! v (+ (string-length ta) i) (vector-ref fb i))))
        (styled-line* (string-append ta tb) v))))

(define (styled-line-fill l start end value)
  (define n (styled-line-length l))
  (unless (and (<= 0 start end n)
               (or (not value) (face? value)))
    (error 'styled-line-fill "invalid range or face"))
  (define fs (make-vector n #f))
  (define old (styled-line-faces l))
  (when old
    (for ([i (in-range n)]) (vector-set! fs i (vector-ref old i))))
  (for ([i (in-range start end)]) (vector-set! fs i value))
  (styled-line* (styled-line-text l) fs))

(define (styled-line-map-faces l f)
  (define text (styled-line-text l))
  (define old (styled-line-faces l))
  (define fs
    (for/vector ([i (in-range (string-length text))])
      (f (and old (vector-ref old i)) i (string-ref text i))))
  (styled-line* text fs))

(define (string-normalize-newlines s)
  (regexp-replace* #rx"\r\n?" s "\n"))

(define (string->styled-lines s [default-face #f])
  (define parts (string-split (string-normalize-newlines s) "\n"
                              #:trim? #f))
  (for/list ([p (in-list (if (null? parts) (list "") parts))])
    (styled-line-from-string p default-face)))

(define (styled-lines->string lines)
  (string-join (map styled-line-text lines) "\n"))
