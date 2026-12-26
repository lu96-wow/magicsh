#lang racket

;;; magicsh/ui/core/context.rkt
;;;
;;; Functional UI boundary:
;;;   * ui-capabilities : host-provided function bundle (IO / session / terminal)
;;;   * ui-context      : session + display profile + capabilities threaded through
;;;                       every UI action
;;;
;;; There is no generic event/effect protocol here.  UI actions are ordinary
;;; functions over immutable state and this explicit context; capabilities are
;;; injected functions so tests can run headlessly with fakes.

(provide
 (struct-out ui-capabilities)
 make-ui-capabilities
 (struct-out ui-context)
 make-ui-context
 ui-context-with-session
 ui-context-with-profile)

;; run-source / run-repl may append an extra notices value (listof string) after
;; the established values; the controller surfaces those in the notices/error
;; window.  Older fakes that return only the base values remain valid.
(struct ui-capabilities
  (run-source        ; (session string) -> (values session' status exit-code-or-#f [notices])
   run-repl          ; (session string) -> (values session' status values exit-code-or-#f [notices])
   run-trap          ; (session string) -> (values session' status exit-code-or-#f [notices])
   print-values!     ; (listof any) -> void
   query-cursor      ; () -> (values ok? row col)
   commit-line!      ; () -> void  (terminal newline / scrollback handoff)
   scroll-up!        ; (lines) -> void
   set-scroll-boundary! ; (#f | bottom-row-exclusive) -> void
   save-snapshot!    ; (session path) -> (values session' notice-string)
   load-snapshot!    ; (session path) -> (values session' notice-string)
   docs-submit       ; (docs-request) -> void
   docs-drain        ; () -> (listof docs-result)
   docs-ready        ; () -> evt (sync returns 'docs)
   docs-stop)        ; () -> void
  #:transparent)

(define (make-ui-capabilities
         #:run-source run-source
         #:run-repl run-repl
         #:run-trap [run-trap (λ (sess _source) (values sess 0 #f '()))]
         #:print-values! print-values!
         #:query-cursor query-cursor
         #:commit-line! commit-line!
         #:scroll-up! scroll-up!
         #:set-scroll-boundary! [set-scroll-boundary! (λ (_boundary) (void))]
         #:save-snapshot! save-snapshot!
         #:load-snapshot! load-snapshot!
         #:docs-submit docs-submit
         #:docs-drain docs-drain
         #:docs-ready docs-ready
         #:docs-stop docs-stop)
  (for ([pair (in-list
               (list (cons 'run-source run-source)
                     (cons 'run-repl run-repl)
                     (cons 'run-trap run-trap)
                     (cons 'print-values! print-values!)
                     (cons 'query-cursor query-cursor)
                     (cons 'commit-line! commit-line!)
                     (cons 'scroll-up! scroll-up!)
                     (cons 'set-scroll-boundary! set-scroll-boundary!)
                     (cons 'save-snapshot! save-snapshot!)
                     (cons 'load-snapshot! load-snapshot!)
                     (cons 'docs-submit docs-submit)
                     (cons 'docs-drain docs-drain)
                     (cons 'docs-ready docs-ready)
                     (cons 'docs-stop docs-stop)))])
    (unless (procedure? (cdr pair))
      (error 'make-ui-capabilities "~a must be a procedure" (car pair))))
  (ui-capabilities run-source run-repl run-trap print-values!
                   query-cursor commit-line! scroll-up! set-scroll-boundary!
                   save-snapshot! load-snapshot!
                   docs-submit docs-drain docs-ready docs-stop))

(struct ui-context (session profile capabilities) #:transparent)

(define (make-ui-context session profile capabilities)
  (unless (ui-capabilities? capabilities)
    (error 'make-ui-context "expected ui-capabilities, got: ~s" capabilities))
  (ui-context session profile capabilities))

(define (ui-context-with-session ctx session)
  (struct-copy ui-context ctx [session session]))

(define (ui-context-with-profile ctx profile)
  (struct-copy ui-context ctx [profile profile]))
