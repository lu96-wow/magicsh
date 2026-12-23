#lang racket

;;; demo/debug-replay.rkt - headless step-by-step state dump for scripted demos
;;;
;;; Replays the same showcase script through the real UI controller and a real
;;; session with in-memory ports, printing input-buffer / mode / cursor /
;;; completion / docs / notices state after every script step.  This is a
;;; debugging tool for writing animation scripts; it does not touch magicsh
;;; core and needs no TTY.
;;;
;;; Usage:
;;;   racket demo/debug-replay.rkt
;;;   racket demo/debug-replay.rkt --screen      ; also dump rendered screen
;;;   racket demo/debug-replay.rkt --events      ; also dump after every char
;;;   racket demo/debug-replay.rkt --from 20 --to 35

(require racket/list
         racket/port
         racket/string
         (prefix-in tui: tui)
         "script-input.rkt"
         "showcase-script.rkt"
         "../magicsh/editor/model.rkt"
         "../magicsh/session.rkt"
         "../magicsh/env/default.rkt"
         "../magicsh/env/runtime.rkt"
         "../magicsh/env/config.rkt"
         "../magicsh/racket/context.rkt"
         "../magicsh/exec/host.rkt"
         "../magicsh/exec/io.rkt"
         "../magicsh/exec/effect.rkt"
         "../magicsh/ui/profile/display-profile.rkt"
         "../magicsh/ui/core/context.rkt"
         "../magicsh/ui/core/controller.rkt"
         "../magicsh/ui/core/input-view.rkt"
         "../magicsh/ui/core/state.rkt"
         "../magicsh/ui/core/window.rkt"
         "../magicsh/ui/core/stack.rkt"
         "../magicsh/ui/apps/completion.rkt"
         "../magicsh/ui/apps/docs.rkt"
         "../magicsh/docs/model.rkt"
         "../magicsh/ui/render/default-view.rkt"
         "../magicsh/ui/render/geometry.rkt")

(struct debug-opts (screen? events? from to) #:transparent)

(define (usage)
  (displayln "usage: racket demo/debug-replay.rkt [--screen] [--events] [--from N] [--to N]")
  (displayln "  --screen   print rendered screen text after each step")
  (displayln "  --events   also print after every typed character event")
  (displayln "  --from N   only print steps with index >= N")
  (displayln "  --to N     only print steps with index <= N"))

(define (parse-args args)
  (let loop ([xs args] [screen? #f] [events? #f] [from 1] [to #f])
    (cond
      [(null? xs) (debug-opts screen? events? from to)]
      [(member (car xs) '("-h" "--help"))
       (usage)
       (exit 0)]
      [(equal? (car xs) "--screen")
       (loop (cdr xs) #t events? from to)]
      [(equal? (car xs) "--events")
       (loop (cdr xs) screen? #t from to)]
      [(member (car xs) '("--from" "--to"))
       (define which (car xs))
       (when (null? (cdr xs))
         (eprintf "~a requires a step number\n" which)
         (exit 1))
       (define n (string->number (cadr xs)))
       (unless (and n (exact-nonnegative-integer? n))
         (eprintf "~a expects an integer, got: ~a\n" which (cadr xs))
         (exit 1))
       (if (equal? which "--from")
           (loop (cddr xs) screen? events? n to)
           (loop (cddr xs) screen? events? from n))]
      [else
       (eprintf "unknown argument: ~a\n" (car xs))
       (usage)
       (exit 1)])))

(define (step-description step)
  (case (car step)
    [(wait) (format "wait ~ams" (cadr step))]
    [(type)
     (format "type ~s (~a chars, ~ams/char)"
             (cadr step)
             (string-length (cadr step))
             (if (>= (length step) 3) (caddr step) default-typing-delay-ms))]
    [(key) (format "key ~s" (cadr step))]
    [(paste) (format "paste ~s" (cadr step))]
    [(resize) (format "resize ~ax~a" (cadr step) (caddr step))]
    [else (format "~s" step)]))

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

(define (screen->text screen)
  (string-join
   (for/list ([r (in-range (screen-height screen))])
     (screen-row-text screen r))
   "\n"))

(define (state-lines st ctx)
  (define iv (ui-state-input st))
  (define pt (input-view-cursor-point iv))
  (define cs (ui-state-completion st))
  (define ds (ui-state-docs st))
  (define pending (ui-completion-auto-pending st))
  (define completion
    (cond
      [(completion-state-open? cs)
       (format "open idx=~a/~a selected=~s cands=~s"
               (completion-state-index cs)
               (length (completion-state-candidates cs))
               (let ([cands (completion-state-candidates cs)]
                     [i (completion-state-index cs)])
                 (and (pair? cands)
                      (< i (length cands))
                      (list-ref cands i)))
               (completion-state-candidates cs))]
      [(and pending (completion-pending? pending))
       (format "pending ~ams" (completion-pending-delay-ms pending))]
      [else "closed"]))
  (define docs-window
    (bottom-stack-ref (ui-state-stack st) 'docs))
  (define docs
    (if (docs-state-open? ds)
        (format "open name=~s pending=~a lines=~a top=~a locked=~a"
                (docs-state-name ds)
                (and (docs-state-request-id ds) #t)
                (length (docs-state-lines ds))
                (if docs-window (window-top-line docs-window) 0)
                (docs-state-locked? ds))
        "closed"))
  (define cwd
    (runtime-env-cwd
     (session-runtime-env (ui-context-session ctx))))
  (list
   (format "mode=~a focus=~a cursor=~a:~a cwd=~a locked=~a"
           (input-view-mode iv)
           (ui-state-focus-id st)
           (point-line pt) (point-column pt)
           cwd
           (input-view-locked? iv))
   (format "buffer=~s" (input-view-text iv))
   (format "completion=~a" completion)
   (format "docs=~a" docs)
   (format "notices=~s" (ui-state-notices st))))

(define (make-debug-environment)
  (define out (open-output-string))
  (define err (open-output-string))
  (define io (io-ports (open-input-string "") out err))
  (define sess0
    (make-session
     #:config-env default-config-env
     #:runtime-env (initial-runtime-env
                    #:cwd (current-directory)
                    #:interactive? #t)
     #:racket-context (make-racket-context)
     #:host default-host
     #:io io))
  (define (run-source* sess source)
    (define-values (s st fx) (session-run-source sess source))
    (values s st (effects-shell-exit-code fx) '()))
  (define (run-repl* sess source)
    (define-values (s st vals fx) (session-eval-repl sess source))
    (values s st vals (effects-shell-exit-code fx) '()))
  (define caps
    (make-ui-capabilities
     #:run-source run-source*
     #:run-repl run-repl*
     #:print-values! (λ (vs) (for ([v (in-list vs)] #:unless (void? v)) (displayln v)))
     #:query-cursor (λ () (values #t 0 0))
     #:commit-line! void
     #:scroll-up! void
     #:save-snapshot! (λ (s p) (values s "saved"))
     #:load-snapshot! (λ (s p) (values s "loaded"))
     #:docs-submit void
     #:docs-drain (λ () '())
     #:docs-ready (λ () never-evt)
     #:docs-stop void))
  (define profile default-display-profile)
  (define ctx (make-ui-context sess0 profile caps))
  (define st (make-default-ui-state
              profile
              #:session sess0
              #:rows 24 #:cols 100
              #:cwd (runtime-env-cwd (session-runtime-env sess0))))
  (values st ctx out err))

(define (replay! script opts)
  (define-values (st0 ctx0 out err) (make-debug-environment))
  (define steps (script-steps script))
  (printf "== debug replay: ~a steps ==\n" (length steps))
  (define st st0)
  (define ctx ctx0)
  (define exit #f)
  (define now 0)
  (define pending-token #f)
  (define completion-deadline #f)

  (define (in-range? idx)
    (and (>= idx (debug-opts-from opts))
         (or (not (debug-opts-to opts))
             (<= idx (debug-opts-to opts)))))

  (define (update-completion-timer!)
    (define p (ui-completion-auto-pending st))
    (cond
      [(not p)
       (set! pending-token #f)
       (set! completion-deadline #f)]
      [(equal? pending-token (completion-pending-token p))
       (void)]
      [else
       (set! pending-token (completion-pending-token p))
       (set! completion-deadline
             (+ now (completion-pending-delay-ms p)))]))

  (define (fire-due-timers!)
    (let loop ()
      (define p (ui-completion-auto-pending st))
      (when (and p completion-deadline (>= now completion-deadline))
        (define-values (s c e)
          (ui-completion-timer st ctx (completion-pending-token p)))
        (set! st s)
        (set! ctx c)
        (when e (set! exit e))
        (update-completion-timer!)
        (loop))))

  (define (advance-time! ms)
    (set! now (+ now ms))
    (fire-due-timers!))

  (define (apply-event! ev)
    (define-values (s c e)
      (cond
        [(tui:key-event? ev)
         (ui-handle-key st ctx
                        (tui:key-event-key ev)
                        (tui:key-event-mods ev))]
        [(tui:paste-event? ev)
         (ui-handle-paste st ctx (tui:paste-event-text ev))]
        [(tui:resize-event? ev)
         (values (ui-resize st
                            (tui:resize-event-rows ev)
                            (tui:resize-event-cols ev))
                 ctx #f)]
        [else (values st ctx #f)]))
    (set! st s)
    (set! ctx c)
    (when e (set! exit e))
    (update-completion-timer!))

  (define (print-step! idx step)
    (when (in-range? idx)
      (printf "\n[~a] t=~as ~a\n"
              idx (real->decimal-string (/ now 1000.0) 3)
              (step-description step))
      (for ([line (in-list (state-lines st ctx))])
        (displayln (string-append "     " line)))
      (when (debug-opts-screen? opts)
        (displayln "     screen:")
        (for ([line (in-list (string-split (screen->text (ui-render st ctx))
                                           "\n" #:trim? #f))])
          (displayln (string-append "     | " line))))))

  (define (print-event! idx label)
    (when (and (in-range? idx) (debug-opts-events? opts))
      (printf "     · t=~as ~a\n"
              (real->decimal-string (/ now 1000.0) 3) label)
      (for ([line (in-list (state-lines st ctx))])
        (displayln (string-append "       " line)))))

  (let loop ([remaining steps] [idx 1])
    (cond
      [(or (null? remaining) exit) (void)]
      [else
       (define step (car remaining))
       (case (car step)
         [(wait)
          (advance-time! (cadr step))]
         [(type)
          (define text (cadr step))
          (define char-delay
            (if (>= (length step) 3) (caddr step) default-typing-delay-ms))
          (define chars (string->list text))
          (for ([ch (in-list chars)] [i (in-naturals)])
            (when (positive? i)
              (advance-time! char-delay))
            (apply-event! (tui:key-event ch (tui:mods #f #f #f)))
            (print-event! idx (format "type char ~s" (string ch))))]
         [(key)
          (define evs (steps->timeline (list step)))
          (when (pair? evs)
            (apply-event! (cdar evs)))]
         [(paste)
          (define evs (steps->timeline (list step)))
          (when (pair? evs)
            (apply-event! (cdar evs)))]
         [(resize)
          (define evs (steps->timeline (list step)))
          (when (pair? evs)
            (apply-event! (cdar evs)))]
         [else
          (error 'debug-replay "unknown step: ~s" step)])
       (print-step! idx step)
       (loop (cdr remaining) (add1 idx))]))

  (printf "\n== final ==\n")
  (printf "exit-code=~s\n" exit)
  (for ([line (in-list (state-lines st ctx))])
    (displayln (string-append "  " line)))
  (printf "stdout=~s\n" (get-output-string out))
  (printf "stderr=~s\n" (get-output-string err)))

(module+ main
  (replay! showcase-script
           (parse-args (vector->list (current-command-line-arguments)))))
