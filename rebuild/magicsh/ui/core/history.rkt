#lang racket

;;; magicsh/ui/core/history.rkt - session-only input history (pure)
;;;
;;; History lives in ui-state as immutable data and is never persisted: one
;;; lane per input mode (shell / repl), oldest entry first.  Each lane keeps
;;; the current browsing index (#f = editing a fresh line) and the draft text
;;; saved when the user first presses Up, so Down at the newest entry restores
;;; whatever was being typed.

(require racket/list
         racket/string)

(provide
 (struct-out ui-history)
 (struct-out history-lane)
 ui-history-empty
 ui-history-lane
 ui-history-entries
 ui-history-browsing?
 ui-history-add
 ui-history-prev
 ui-history-next
 ui-history-reset-browse)

(struct history-lane
  (entries   ; listof string, oldest -> newest
   index     ; #f | exact-nonnegative-integer into entries
   draft)    ; string saved when browsing started
  #:transparent)

(struct ui-history
  (lanes)     ; hash: mode symbol -> history-lane
  #:transparent)

(define empty-lane (history-lane '() #f ""))

(define (ui-history-empty)
  (ui-history (hash)))

(define (ui-history-lane h mode)
  (hash-ref (ui-history-lanes h) mode empty-lane))

(define (ui-history-entries h [mode 'shell])
  (history-lane-entries (ui-history-lane h mode)))

(define (ui-history-browsing? h mode)
  (and (history-lane-index (ui-history-lane h mode)) #t))

(define (set-lane h mode lane)
  (ui-history (hash-set (ui-history-lanes h) mode lane)))

;; Append a submitted entry.  Blank input and immediate duplicates are ignored.
;; Any submission ends browsing and clears the saved draft.
(define (ui-history-add h mode text)
  (define s (if (string? text) text ""))
  (if (string=? (string-trim s) "")
      h
      (let* ([lane (ui-history-lane h mode)]
             [entries (history-lane-entries lane)]
             [entries* (if (and (pair? entries) (string=? (last entries) s))
                           entries
                           (append entries (list s)))])
        (set-lane h mode (history-lane entries* #f "")))))

;; Recall the previous entry (toward older).  Returns (values h' text-or-#f);
;; text is #f when the lane is empty.  The first call saves current-text as the
;; draft to restore when navigating forward past the newest entry.
(define (ui-history-prev h mode current-text)
  (define lane (ui-history-lane h mode))
  (define entries (history-lane-entries lane))
  (cond
    [(null? entries) (values h #f)]
    [else
     (define idx (history-lane-index lane))
     (define idx* (cond
                    [(not idx) (sub1 (length entries))]
                    [(> idx 0) (sub1 idx)]
                    [else idx]))
     (define draft (if idx
                       (history-lane-draft lane)
                       (if (string? current-text) current-text "")))
     (define lane* (history-lane entries idx* draft))
     (values (set-lane h mode lane*) (list-ref entries idx*))]))

;; Move toward newer entries.  Past the newest entry, stop browsing and return
;; the saved draft (or current-text if not browsing).
(define (ui-history-next h mode current-text)
  (define lane (ui-history-lane h mode))
  (define entries (history-lane-entries lane))
  (define idx (history-lane-index lane))
  (cond
    [(not idx) (values h (if (string? current-text) current-text ""))]
    [else
     (define next-idx (add1 idx))
     (cond
       [(>= next-idx (length entries))
        (define draft (history-lane-draft lane))
        (values (set-lane h mode (history-lane entries #f "")) draft)]
       [else
        (define lane* (history-lane entries next-idx
                                    (history-lane-draft lane)))
        (values (set-lane h mode lane*) (list-ref entries next-idx))])]))

;; Editing recalled text ends history browsing while keeping entries intact.
(define (ui-history-reset-browse h mode)
  (define lane (ui-history-lane h mode))
  (if (history-lane-index lane)
      (set-lane h mode (history-lane (history-lane-entries lane) #f ""))
      h))
