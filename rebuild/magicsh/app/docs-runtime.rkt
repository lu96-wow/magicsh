#lang racket

;;; rebuild/magicsh/app/docs-runtime.rkt - docs helper-process runtime
;;;
;;; Launches the docs helper as a real OS process (see docs/helper-main.rkt)
;;; through the unified child manager.  The main process never loads xref /
;;; blueboxes / man / subprocess machinery for docs, and Racket helper threads
;;; cannot disturb the shell's signalfd/SIGCHLD state.
;;;
;;; Public surface is unchanged:
;;;   docs-runtime-submit! / docs-runtime-drain! /
;;;   docs-runtime-ready-evt / docs-runtime-stop!

(require racket/list
         racket/path
         racket/runtime-path
         racket/system
         "../docs/async.rkt"
         "../docs/model.rkt"
         "../docs/protocol.rkt"
         "../os/linux/helper-process.rkt"
         "../os/linux/signal.rkt")

(provide
 make-docs-runtime
 docs-runtime-submit!
 docs-runtime-drain!
 docs-runtime-ready-evt
 docs-runtime-stop!)

(define-runtime-path helper-main-path "../docs/helper-main.rkt")

(struct docs-runtime
  (mailbox
   lock
   [helper #:mutable]
   [receiver #:mutable]
   [started? #:mutable]
   [start-error #:mutable]
   [pending #:mutable]) ; hash request-id -> request
  #:transparent)

(define (make-docs-runtime)
  (docs-runtime (make-docs-mailbox)
                (make-semaphore 1)
                #f #f #f #f
                (make-hash)))

(define (with-docs-lock rt thunk)
  (call-with-semaphore (docs-runtime-lock rt) thunk))

(define (docs-racket-exe)
  (define p
    (or (find-executable-path "racket")
        (let ([p (find-system-path 'exec-file)])
          (and (path? p) p))))
  (and p (path->string p)))

(define (docs-request-error-result req msg)
  (docs-result (hash-ref req 'id #f)
               'error
               (hash-ref req 'name "docs")
               (hash-ref req 'target-kind 'docs)
               (hash-ref req 'source 'shell)
               (list "docs" "── 文档 ──" (format "docs helper 错误：~a" msg))
               (hash 'service 'helper)))

(define (post-request-error! rt req msg)
  (docs-mailbox-post! (docs-runtime-mailbox rt)
                      (docs-request-error-result req msg)))

(define (clear-docs-helper! rt)
  (with-docs-lock
   rt
   (λ ()
     (set-docs-runtime-helper! rt #f)
     (set-docs-runtime-receiver! rt #f)
     (set-docs-runtime-started?! rt #f))))

;; Receiver thread: blocks on helper stdout, converts plain lists to results,
;; and reports pending request failures if the helper dies unexpectedly.
(define (start-docs-receiver! rt hp)
  (define receiver
    (thread
     (λ ()
       (let loop ()
         (define msg
           (with-handlers ([exn? (λ (e) (cons 'helper-eof (exn-message e)))])
             (define v (helper-read! hp))
             (if (eof-object? v)
                 (cons 'helper-eof "helper exited")
                 v)))
         (cond
           [(and (pair? msg) (eq? (car msg) 'helper-eof))
            (define reason (cdr msg))
            (define hp* (with-docs-lock rt (λ () (docs-runtime-helper rt))))
            (when (eq? hp* hp)
              (clear-docs-helper! rt)
              (helper-close-ports! hp)
              (with-handlers ([exn? void])
                (helper-terminate! hp #:grace-ms 50)))
            ;; Fail every pending request still owned by this helper.
            (define pending
              (with-docs-lock
               rt
               (λ ()
                 (define p (docs-runtime-pending rt))
                 (set-docs-runtime-pending! rt (make-hash))
                 p)))
            (for ([(id req) (in-hash pending)])
              (post-request-error! rt req reason))]
           [else
            (define res
              (with-handlers
                  ([exn? (λ (e)
                           (docs-result #f 'error "docs" 'docs 'helper
                                        (list "docs" "── 文档 ──"
                                              (format "docs helper 消息错误：~a"
                                                      (exn-message e)))
                                        (hash 'service 'helper)))])
                (list->docs-result msg)))
            (with-docs-lock
             rt
             (λ ()
               (define id (docs-result-id res))
               (define pend (docs-runtime-pending rt))
               (when (and id (hash-has-key? pend id))
                 (hash-remove! pend id))))
            (docs-mailbox-post! (docs-runtime-mailbox rt) res)
            (loop)])))))
  (with-docs-lock rt (λ () (set-docs-runtime-receiver! rt receiver))))

(define (ensure-docs-started! rt)
  ;; Idempotent in the shell process (boot installs it first); also keeps
  ;; standalone tests/embedders on the same signalfd policy before the guard.
  (void (install-signal-policy!))
  (define already?
    (with-docs-lock rt (λ () (docs-runtime-started? rt))))
  (cond
    [already? rt]
    [else
     (define started-here?
       (with-docs-lock
        rt
        (λ ()
          (if (docs-runtime-started? rt)
              #f
              (begin (set-docs-runtime-started?! rt #t)
                     (set-docs-runtime-start-error! rt #f)
                     #t)))))
     (when started-here?
       (with-handlers
           ([exn?
             (λ (e)
               (with-docs-lock
                rt
                (λ ()
                  (set-docs-runtime-started?! rt #f)
                  (set-docs-runtime-start-error! rt (exn-message e)))))])
         (define exe (docs-racket-exe))
         (unless exe
           (error 'docs-runtime "cannot find racket executable for docs helper"))
         (define hp
           (start-helper-process
            (list exe (path->string helper-main-path))
            #:meta 'docs-helper))
         ;; Hard invariant: launching docs must not introduce a thread in the
         ;; shell process that unblocks shell signals/SIGCHLD.
         (define violations (shell-signal-mask-violations))
         (unless (null? violations)
           (helper-terminate! hp #:grace-ms 50)
           (error 'docs-runtime
                  "shell signal-mask invariant broken by threads: ~a"
                  violations))
         (with-docs-lock rt (λ () (set-docs-runtime-helper! rt hp)))
         (start-docs-receiver! rt hp)))
     rt]))

(define (docs-runtime-submit! rt req)
  (ensure-docs-started! rt)
  (define hp (with-docs-lock rt (λ () (docs-runtime-helper rt))))
  (cond
    [(not hp)
     (define err
       (with-docs-lock rt (λ () (docs-runtime-start-error rt))))
     (post-request-error! rt req (or err "docs helper 启动失败"))]
    [else
     (define id (hash-ref req 'id #f))
     (when id
       (with-docs-lock
        rt
        (λ ()
          (hash-set! (docs-runtime-pending rt) id req))))
     (with-handlers
         ([exn?
           (λ (e)
             (when id
               (with-docs-lock
                rt
                (λ () (hash-remove! (docs-runtime-pending rt) id))))
             (post-request-error! rt req (exn-message e)))])
       (helper-send! hp (list 'docs-request req)))])
  (void))

(define (docs-runtime-drain! rt)
  (docs-mailbox-drain! (docs-runtime-mailbox rt)))

(define (docs-runtime-ready-evt rt)
  (docs-mailbox-ready-evt (docs-runtime-mailbox rt)))

(define (docs-runtime-stop! rt)
  (define hp (with-docs-lock rt (λ () (docs-runtime-helper rt))))
  (define recv (with-docs-lock rt (λ () (docs-runtime-receiver rt))))
  (when hp
    (with-handlers ([exn? void])
      (helper-send! hp '(docs-shutdown))))
  (when (and recv (thread-running? recv))
    (with-handlers ([exn? void]) (kill-thread recv)))
  (when hp
    (with-handlers ([exn? void])
      (helper-terminate! hp #:grace-ms 300 #:timeout-ms 2000)))
  (with-docs-lock
   rt
   (λ ()
     (set-docs-runtime-helper! rt #f)
     (set-docs-runtime-receiver! rt #f)
     (set-docs-runtime-started?! rt #f)
     (set-docs-runtime-start-error! rt #f)
     (set-docs-runtime-pending! rt (make-hash))))
  (void))
