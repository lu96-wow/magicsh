#lang racket

;;; rebuild/magicsh/app/session-capabilities.rkt
;;;
;;; Build the real host capability bundle for the TUI:
;;;   * foreground shell/s-exp execution through the terminal lease
;;;   * DSR cursor query / commit-line / scroll terminal controls via display-host
;;;   * snapshot file IO
;;; The redraw? box is set when a capability performs terminal control directly
;;; (newline/scroll), telling the host loop to invalidate its cached screen.

(require racket/list
         racket/pretty
         "../ui/core/context.rkt"
         "../ui/render/op.rkt"
         "../output/host.rkt"
         "../tty/lease.rkt"
         "../tty/terminal.rkt"
         "lease-runtime.rkt"
         "snapshot-ops.rkt"
         "docs-runtime.rkt")

(provide make-session-capabilities)

(define (make-session-capabilities lease term display-host redraw-box)
  (define docs (make-docs-runtime))
  (define (write-ops! ops)
    ((display-host-write-ops! display-host) ops)
    ((display-host-flush! display-host)))
  (make-ui-capabilities
   #:run-source (λ (sess source)
                  (lease-run-command lease term sess source))
   #:run-sexp (λ (sess source)
                (lease-run-sexp lease term sess source))
   #:print-values! (λ (values-list)
                     (for ([v (in-list values-list)] #:unless (void? v))
                       (pretty-print v)))
   #:query-cursor (λ ()
                    (with-handlers ([exn? (λ (e) (values #f 0 0))])
                      (lease-query-cursor! lease)))
   #:commit-line! (λ ()
                    (write-ops! (list (op-newline)))
                    (set-box! redraw-box #t))
   #:scroll-up! (λ (n)
                  (define k (max 0 n))
                  (when (> k 0)
                    (define rows (terminal-rows term))
                    (when (> rows 1)
                      (write-ops! (list (op-scroll-region 0 (sub1 rows))
                                        (op-scroll-up k)
                                        (op-scroll-region-reset))))
                    (set-box! redraw-box #t)))
   #:save-snapshot! save-session-snapshot!
   #:load-snapshot! load-session-snapshot!
   #:docs-submit (λ (req) (docs-runtime-submit! docs req))
   #:docs-drain (λ () (docs-runtime-drain! docs))
   #:docs-ready (λ () (docs-runtime-ready-evt docs))
   #:docs-stop (λ () (docs-runtime-stop! docs))))
