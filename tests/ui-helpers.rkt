#lang racket

;;; Shared headless helpers for UI tests: fake sessions, capabilities, context.

(require racket/list
         "../magicsh/env/config.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/session.rkt"
         "../magicsh/settings.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/render/geometry.rkt"
         "../magicsh/ui/render/styled.rkt")

(provide
 make-memory-io
 make-test-session
 make-test-ui
 fire-completion-timer
 log-items
 screen-text
 screen-row-text)

;; Simulate the TUI loop's delayed repl completion timer event.
(define (fire-completion-timer st ctx [token #f])
  (define pending (ui-completion-auto-pending st))
  (cond
    [(not pending) st]
    [else
     (define tok (or token (completion-pending-token pending)))
     (define-values (st* _ctx _exit)
       (ui-completion-timer st ctx tok))
     st*]))

(define (make-memory-io)
  (define out (open-output-string))
  (define err (open-output-string))
  (values (io-ports (open-input-string "") out err) out err))

(define (make-test-session
         #:cfg [cfg default-config-env]
         #:profile [profile default-display-profile]
         #:cwd [cwd "/work"]
         #:env [env (hash "HOME" "/work")])
  (define-values (io _out _err) (make-memory-io))
  (make-session
   #:config-env cfg
   #:runtime-env (initial-runtime-env #:cwd cwd #:env env)
   #:racket-context (make-racket-context)
   #:host (make-host (λ (_argv _env _cwd _io) 0))
   #:io io))

;; Returns (values state context log-box).  log is a list in reverse
;; chronological order via log-items.
(define (make-test-ui profile
                      #:cfg [cfg default-config-env]
                      #:cwd [cwd "/work"]
                      #:rows [rows 12]
                      #:cols [cols 60]
                      #:anchor-row [anchor-row 0]
                      #:anchor-col [anchor-col 0]
                      #:cursor-results [cursor-results (list (list #t 0 0))]
                      #:settings [settings default-settings]
                      #:run-source [run-source #f]
                      #:run-repl [run-repl #f]
                      #:save-snapshot [save-snapshot #f]
                      #:load-snapshot [load-snapshot #f]
                      #:docs-submit [docs-submit #f]
                      #:docs-drain [docs-drain #f]
                      #:docs-ready [docs-ready #f]
                      #:docs-stop [docs-stop #f])
  (define log (box '()))
  (define (record! x) (set-box! log (cons x (unbox log))))
  (define cursor-queue (box cursor-results))
  (define (next-cursor!)
    (define q (unbox cursor-queue))
    (if (pair? q)
        (begin (set-box! cursor-queue (cdr q))
               (apply values (car q)))
        (values #t 0 0)))
  (define caps
    (make-ui-capabilities
     #:run-source
     (or run-source
         (λ (sess source)
           (record! (list 'run-source source))
           (values sess 0 #f)))
     #:run-repl
     (or run-repl
         (λ (sess source)
           (record! (list 'run-repl source))
           (values sess 0 '(42) #f)))
     #:print-values! (λ (vs) (record! (list 'print-values vs)))
     #:query-cursor next-cursor!
     #:commit-line! (λ () (record! 'commit-line))
     #:scroll-up! (λ (n) (record! (list 'scroll-up n)))
     #:save-snapshot!
     (or save-snapshot
         (λ (sess path)
           (record! (list 'save-snapshot path))
           (values sess (format "saved ~a" path))))
     #:load-snapshot!
     (or load-snapshot
         (λ (sess path)
           (record! (list 'load-snapshot path))
           (values sess (format "loaded ~a" path))))
     #:docs-submit
     (or docs-submit
         (λ (req) (record! (list 'docs-submit req))))
     #:docs-drain
     (or docs-drain (λ () '()))
     #:docs-ready
     (or docs-ready (λ () (never-evt)))
     #:docs-stop
     (or docs-stop (λ () (void)))))
  (define sess (make-test-session #:cfg cfg #:profile profile #:cwd cwd))
  (define ctx (make-ui-context sess profile caps))
  (define st (make-default-ui-state
              profile
              #:session sess
              #:rows rows #:cols cols
              #:cwd cwd
              #:anchor-row anchor-row #:anchor-col anchor-col
              #:settings settings))
  (values st ctx log))

(define (log-items log)
  (reverse (unbox log)))

(define (screen-row-text screen r)
  (define runs (sort (screen-row screen r) < #:key run-column))
  (define chars '())
  (define col 0)
  (for ([run (in-list runs)])
    (define gap (max 0 (- (run-column run) col)))
    (for ([_ (in-range gap)]) (set! chars (cons #\space chars)))
    (for ([ch (in-string (run-text run))]) (set! chars (cons ch chars)))
    (set! col (+ (run-column run) (run-length run))))
  (list->string (reverse chars)))

(define (screen-text screen)
  (string-join (for/list ([r (in-range (screen-height screen))])
                 (screen-row-text screen r))
               "\n"))
