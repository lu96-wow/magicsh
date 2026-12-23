#lang racket

;;; magicsh/docs/model.rkt - pure docs window state / history / lock
;;;
;;; The docs application is a normal bottom window.  Its business state lives
;;; in window.meta['docs] as a docs-state value:
;;;
;;;   * entries / index : successful docs history (old -> new)
;;;   * locked?         : per-entry lock; locked entries survive FIFO trimming
;;;   * request-*       : the single in-flight async docs job
;;;   * pending-*       : preview shown while the job runs and failure fallback
;;;
;;; Result construction is validated by `make-docs-result`; helper/UI boundaries
;;; use the codec in docs/protocol.rkt for plain-data wire encoding.
;;;
;;; Nothing here performs IO, consults config-env, or touches the terminal.

(require racket/list
         racket/string
         "text.rkt")

(provide
 (struct-out docs-entry)
 (struct-out docs-result)
 make-docs-result
 (struct-out docs-state)
 empty-docs-state
 docs-faces
 docs-queue-limit
 docs-make-entry
 docs-current-entry
 docs-state-locked?
 docs-history-add
 docs-history-step
 docs-history-toggle-lock
 docs-state-set-preview
 docs-state-pending-silent
 docs-state-clear-request
 docs-state-clear-pending
 docs-state-fail-query
 docs-state-show-failure
 docs-state-restore-pending
 docs-state-set-open
 docs-state-with-request)

(define docs-queue-limit 20)

(struct docs-entry
  (name
   kind        ; 'builtin | 'sh-def | 'shell-function | 'alias
               ; | 'external | 'racket-library | 'repl-builtin ...
   source      ; 'shell | 'repl
   lines
   faces
   locked?
   meta)
  #:transparent)

(struct docs-result
  (id
   status      ; 'ok | 'missing | 'error
   name
   kind
   source
   lines
   meta)
  #:transparent)

(define (make-docs-result id status name kind source lines [meta (hash)])
  (unless (or (not id) (exact-integer? id))
    (error 'make-docs-result "id must be #f or an exact integer, got: ~s" id))
  (unless (memq status '(ok missing error))
    (error 'make-docs-result "status must be ok/missing/error, got: ~s" status))
  (unless (string? name)
    (error 'make-docs-result "name must be a string, got: ~s" name))
  (unless (symbol? kind)
    (error 'make-docs-result "kind must be a symbol, got: ~s" kind))
  (unless (symbol? source)
    (error 'make-docs-result "source must be a symbol, got: ~s" source))
  (unless (and (list? lines) (andmap string? lines))
    (error 'make-docs-result "lines must be a list of strings, got: ~s" lines))
  (unless (hash? meta)
    (error 'make-docs-result "meta must be a hash, got: ~s" meta))
  (docs-result id status name kind source lines meta))

(struct docs-state
  (open?
   entries     ; (listof docs-entry), old -> new
   index       ; current entry index | #f
   request-id
   request-name
   request-mode ; 'manual | 'auto | 'follow | #f
   pending-display?
   pending-prev-lines
   pending-prev-faces
   pending-prev-name
   name
   lines
   faces
   next-id
   meta)
  #:transparent)

(define (docs-faces lines)
  (for/list ([line (in-list lines)] [i (in-naturals)])
    (cond
      [(zero? i) 'docs-title]
      [(string-prefix? line "──") 'docs-section]
      [(docs-loading-line? line) 'docs-dim]
      [(docs-error-line? line) 'docs-error]
      [else 'docs-body])))

(define no-docs-lines docs-empty-lines)

(define empty-docs-state
  (docs-state #f
              '()
              #f
              #f #f #f
              #f #f #f #f
              docs-empty-title
              no-docs-lines
              (docs-faces no-docs-lines)
              0
              (hash)))

(define (docs-make-entry name kind source lines [meta (hash)])
  (docs-entry name kind source lines (docs-faces lines) #f meta))

(define (docs-current-entry ps)
  (and (docs-state? ps)
       (let ([es (docs-state-entries ps)]
             [i (docs-state-index ps)])
         (and i
              (exact-nonnegative-integer? i)
              (< i (length es))
              (list-ref es i)))))

(define (docs-state-locked? ps)
  (let ([e (docs-current-entry ps)])
    (and e (docs-entry-locked? e) #t)))

(define (entry-index es entry)
  (let loop ([xs es] [i 0])
    (cond
      [(null? xs) #f]
      [(eq? (car xs) entry) i]
      [else (loop (cdr xs) (add1 i))])))

(define (trim-history entries keep-entry [limit docs-queue-limit])
  (define max-entries (max 1 limit))
  (let loop ([es entries])
    (cond
      [(<= (length es) max-entries) es]
      [else
       (define drop-i
         (for/first ([e (in-list es)]
                     [i (in-naturals)]
                     #:when (not (eq? e keep-entry))
                     #:when (not (docs-entry-locked? e)))
           i))
       (cond
         [(not drop-i) es]
         [else
          (loop (append (take es drop-i) (drop es (add1 drop-i))))])])))

(define (docs-state-clear-request ps)
  (struct-copy docs-state ps
               [request-id #f]
               [request-name #f]
               [request-mode #f]))

(define (docs-state-clear-pending ps)
  (struct-copy docs-state ps
               [pending-display? #f]
               [pending-prev-lines #f]
               [pending-prev-faces #f]
               [pending-prev-name #f]))

(define (clear-request+pending ps)
  (docs-state-clear-pending (docs-state-clear-request ps)))

(define (bump-display ps lines faces name)
  (struct-copy docs-state ps
               [lines lines]
               [faces faces]
               [name name]))

(define (docs-state-set-open ps open?)
  (struct-copy docs-state ps [open? (and open? #t)]))

(define (docs-state-with-request ps id name mode)
  (struct-copy docs-state ps
               [request-id id]
               [request-name name]
               [request-mode mode]))

(define (docs-state-set-preview ps lines)
  (define faces (docs-faces lines))
  (define name (and (pair? lines) (car lines)))
  (struct-copy docs-state ps
               [lines lines]
               [faces faces]
               [name name]
               [pending-display? #t]
               [pending-prev-lines (docs-state-lines ps)]
               [pending-prev-faces (docs-state-faces ps)]
               [pending-prev-name (docs-state-name ps)]))

;; Same-name re-query: do not overwrite current display while the job runs.
(define (docs-state-pending-silent ps)
  (docs-state-clear-pending ps))

(define (docs-history-add ps entry [display? #t] [limit docs-queue-limit])
  (define old-current (docs-current-entry ps))
  (define es0 (append (docs-state-entries ps) (list entry)))
  (define es (trim-history es0 old-current limit))
  (define new-index
    (if display?
        (entry-index es entry)
        (or (and old-current (entry-index es old-current))
            (let ([i (docs-state-index ps)])
              (and i (< i (length es)) i))
            0)))
  (define ps1 (clear-request+pending
               (struct-copy docs-state ps
                            [entries es]
                            [index new-index])))
  (if (and display? new-index)
      (let ([e (list-ref es new-index)])
        (bump-display ps1
                      (docs-entry-lines e)
                      (docs-entry-faces e)
                      (docs-entry-name e)))
      ps1))

(define (docs-state-show-index ps i)
  (define es (docs-state-entries ps))
  (define e (list-ref es i))
  (define ps1 (clear-request+pending
               (struct-copy docs-state ps [index i])))
  (bump-display ps1
                (docs-entry-lines e)
                (docs-entry-faces e)
                (docs-entry-name e)))

(define (docs-history-step ps step)
  (define es (docs-state-entries ps))
  (define i (docs-state-index ps))
  (cond
    [(or (not i) (null? es))
     (values ps #f)]
    [else
     (define ni (max 0 (min (sub1 (length es)) (+ i step))))
     (if (= ni i)
         (values ps #f)
         (values (docs-state-show-index ps ni) #t))]))

(define (docs-history-toggle-lock ps)
  (define es (docs-state-entries ps))
  (define i (docs-state-index ps))
  (cond
    [(or (not i) (>= i (length es)))
     (values ps #f #f)]
    [else
     (define e (list-ref es i))
     (define locked* (not (docs-entry-locked? e)))
     (define e* (struct-copy docs-entry e [locked? locked*]))
     (define es* (for/list ([x (in-list es)] [k (in-naturals)])
                   (if (= k i) e* x)))
     (values (struct-copy docs-state ps [entries es*]) #t locked*)]))

(define (loading-preview-lines? lines)
  (and (pair? lines)
       (docs-loading-line? (last lines))))

(define (prev-has-content? ps)
  (and (docs-state-pending-display? ps)
       (let ([pl (docs-state-pending-prev-lines ps)])
         (and (pair? pl)
              (not (equal? pl no-docs-lines))))))

;; Query failure/missing: keep a locked display, otherwise restore a previous
;; real display when the query overwrote it, or show failure lines.
(define (docs-state-fail-query ps [failure-lines #f])
  (define cur (docs-current-entry ps))
  (define locked-display? (and cur (not (docs-state-pending-display? ps))))
  (cond
    [locked-display?
     (clear-request+pending ps)]
    [(prev-has-content? ps)
     (define ps1 (clear-request+pending ps))
     (bump-display ps1
                   (docs-state-pending-prev-lines ps)
                   (docs-state-pending-prev-faces ps)
                   (docs-state-pending-prev-name ps))]
    [failure-lines
     (define ps1 (clear-request+pending ps))
     (bump-display ps1
                   failure-lines
                   (docs-faces failure-lines)
                   (and (pair? failure-lines) (car failure-lines)))]
    [else
     (define cleared (clear-request+pending ps))
     (cond
       [(not (loading-preview-lines? (docs-state-lines cleared))) cleared]
       [else
        (define name (or (docs-state-name cleared) "docs"))
        (define lines (docs-failed-lines name))
        (bump-display cleared lines (docs-faces lines) name)])]))

(define (docs-state-show-failure ps lines)
  (define ps1 (clear-request+pending ps))
  (bump-display ps1 lines (docs-faces lines)
                (and (pair? lines) (car lines))))

(define (docs-state-restore-pending ps)
  (cond
    [(docs-state-pending-display? ps)
     (define lines (docs-state-pending-prev-lines ps))
     (define faces (docs-state-pending-prev-faces ps))
     (define name (docs-state-pending-prev-name ps))
     (define ps1 (clear-request+pending ps))
     (bump-display ps1 lines faces name)]
    [else (clear-request+pending ps)]))
