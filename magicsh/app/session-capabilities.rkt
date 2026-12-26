#lang racket

;;; magicsh/app/session-capabilities.rkt
;;;
;;; Build the real host capability bundle for the TUI:
;;;   * foreground shell/repl execution through the terminal lease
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
  ;; Active input-area scroll boundary (exclusive bottom row), or #f for full
  ;; screen.  Keeping the terminal scroll region bounded by the bottom dock top
  ;; makes newline/command output scroll only the input/history area while the
  ;; dock stays fixed.
  (define scroll-boundary (box #f))
  (define applied-boundary (box #f)) ; #f = unset, else (cons boundary rows)
  (define (write-ops! ops)
    ((display-host-write-ops! display-host) ops)
    ((display-host-flush! display-host)))
  (make-ui-capabilities
   #:run-source (λ (sess source)
                  (begin0 (lease-run-command lease term sess source)
                    ;; A foreground program may reset/modify scroll margins.
                    (set-box! applied-boundary #f)))
   #:run-repl (λ (sess source)
                (begin0 (lease-run-repl lease term sess source)
                  (set-box! applied-boundary #f)))
   #:run-trap (λ (sess source)
                (begin0 (lease-run-trap lease term sess source)
                  (set-box! applied-boundary #f)))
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
                      (define b (unbox scroll-boundary))
                      (define bounded? (and b (< b rows)))
                      (define region-bottom
                        (if bounded? (sub1 b) (sub1 rows)))
                      (write-ops!
                       (list (op-scroll-region 0 region-bottom)
                             (op-scroll-up k)
                             (if bounded?
                                 (op-scroll-region 0 region-bottom)
                                 (op-scroll-region-reset)))))
                    (set-box! redraw-box #t)))
   #:set-scroll-boundary!
   (λ (boundary)
     (define rows (terminal-rows term))
     (define b (and boundary
                    (> rows 1)
                    (max 1 (min boundary rows))))
     (set-box! scroll-boundary b)
     (define key (cons b rows))
     (unless (equal? (unbox applied-boundary) key)
       (set-box! applied-boundary key)
       (if (and b (< b rows))
           (write-ops! (list (op-scroll-region 0 (sub1 b))))
           (write-ops! (list (op-scroll-region-reset))))))
   #:save-snapshot! save-session-snapshot!
   #:load-snapshot! load-session-snapshot!
   #:docs-submit (λ (req) (docs-runtime-submit! docs req))
   #:docs-drain (λ () (docs-runtime-drain! docs))
   #:docs-ready (λ () (docs-runtime-ready-evt docs))
   #:docs-stop (λ () (docs-runtime-stop! docs))))
