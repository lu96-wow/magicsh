#lang racket

;;; magicsh/editor/pair.rkt - pure auto-pair specs and decisions
;;;
;;; Typed-symbol pairing rules, modeled after edit-tui/plugins/pair.rkt but
;;; kept pure: this module only inspects a document/point/mode and returns a
;;; decision; editor/edit.rkt applies the actual document edits.
;;;
;;; Rules:
;;;   * typing a closing symbol when the next char is the same -> skip over it
;;;   * typing an opening symbol -> insert open+close, caret stays between
;;;   * if the next char is the matching close but already owns an opener
;;;     before the caret, insert a fresh pair; an orphan close is reused
;;;   * symmetric quotes (" / ') skip when the next char is the same quote
;;;   * backspace between an empty pair / delete on an empty pair removes both
;;;
;;; `current-pair-specs` lets a profile/caller customize per-mode pairs; the
;;; default covers brackets and quotes for shell/repl.  Angle brackets are not
;;; paired by default because < > are shell redirection operators and Racket
;;; comparison identifiers, not bracket syntax.

(require "model.rkt"
         "repl-scan.rkt"
         "shell-scan.rkt")

(provide
 default-pair-specs
 current-pair-specs
 pair-specs-for-mode
 pair-close-char
 pair-open-char?
 pair-close-char?
 pair-insert-action
 pair-backspace-delete?
 pair-delete-forward?)

(define default-pair-specs
  (hash
   'shell (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\})
                (cons #\" #\") (cons #\' #\'))
   'repl  (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\})
                (cons #\" #\"))))

(define current-pair-specs
  (make-parameter default-pair-specs))

(define (pair-specs-for-mode mode)
  (define specs (current-pair-specs))
  (cond
    [(not (hash? specs)) '()]
    [else (hash-ref specs mode
                    (hash-ref specs 'shell '()))]))

(define (pair-close-char mode open)
  (define p (assq open (pair-specs-for-mode mode)))
  (and p (cdr p)))

(define (pair-open-char? mode c)
  (and (pair-close-char mode c) #t))

(define (pair-close-char? mode c)
  (and (memv c (map cdr (pair-specs-for-mode mode))) #t))

;; ── point helpers ─────────────────────────────────────────────────────

(define (char-at-point doc pt)
  (define line (point-line pt))
  (define col (point-column pt))
  (and (>= line 0)
       (< line (document-line-count doc))
       (let ([s (doc-ref doc line)])
         (and (< col (string-length s))
              (string-ref s col)))))

(define (char-before-point doc pt)
  (define line (point-line pt))
  (define col (point-column pt))
  ;; Do not cross a line boundary: at column 0 the preceding character is a
  ;; newline, not the last character of the previous line.  Returning that
  ;; character would make backspace at the start of a line detect a bogus
  ;; auto-pair (e.g. previous line ending in '(' and this line starting with
  ;; ')') and delete the newline together with this line's close char.
  (and (> col 0)
       (>= line 0)
       (< line (document-line-count doc))
       (let ([s (doc-ref doc line)])
         (and (<= col (string-length s))
              (string-ref s (sub1 col))))))

;; The next close char is "owned" when it already matches an opener located
;; before the caret.  Reusing it would close the enclosing opener, so a new
;; close must be inserted instead.  We reuse the mode scanner's pair map so
;; brackets inside strings/comments are ignored consistently with highlighting.
(define (closer-owned? doc pt mode)
  (define text (document->string doc))
  (define line (point-line pt))
  (define col (point-column pt))
  (define pair
    (if (eq? mode 'repl)
        (let ([scan (scan-repl-text text)])
          (repl-pair-at scan line col))
        (let ([scan (scan-shell-text text)])
          (shell-pair-at scan line col))))
  (and pair (point<? (make-point (car pair) (cdr pair)) pt)))

;; ── insert decision ───────────────────────────────────────────────────

;; Returns one of:
;;   'skip          : do not insert, move caret over the existing close char
;;   'pair          : insert open+close, caret between
;;   'insert        : ordinary single-char insertion
(define (pair-insert-action doc pt c mode)
  (define open-close (assq c (pair-specs-for-mode mode)))
  (define next (char-at-point doc pt))
  (cond
    ;; Closing symbol already present at the right: skip over it.  Symmetric
    ;; quotes are in the close table too, so the same rule handles them.
    [(and (pair-close-char? mode c) (eqv? next c)) 'skip]
    [(not open-close) 'insert]
    [else
     (define close (cdr open-close))
     (cond
       [(eqv? c close) 'pair]
       [(eqv? next close)
        (if (closer-owned? doc pt mode) 'pair 'insert)]
       [else 'pair])]))

;; ── delete decisions ──────────────────────────────────────────────────

;; caret is between an open symbol and its matching close symbol.
(define (pair-backspace-delete? doc caret mode)
  (define left (char-before-point doc caret))
  (define right (char-at-point doc caret))
  (and left right
       (let ([close (pair-close-char mode left)])
         (and close (eqv? close right)))))

;; caret is just before an empty pair "()"/"\"\""/etc.
(define (pair-delete-forward? doc caret mode)
  (define open (char-at-point doc caret))
  (define after (char-at-point doc (point-right doc caret)))
  (and open after
       (let ([close (pair-close-char mode open)])
         (and close (eqv? close after)))))
