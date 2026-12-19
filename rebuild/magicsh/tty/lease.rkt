#lang racket

;;; rebuild/magicsh/tty/lease.rkt - terminal lease for foreground process handoff
;;;
;;; Responsibility:
;;;   * release: flush output, pause interactive terminal features, restore the
;;;     outer (cooked) termios so a foreground program can use the tty normally
;;;   * acquire: restore the shell's raw termios snapshot and resume features
;;;   * lease-run!: exception-safe release -> thunk -> acquire (always reacquires
;;;     before re-raising)
;;;   * lease-query-cursor!: ask the terminal for the real cursor position with a
;;;     DSR query (CSI 6n) via racket-tui's update-cursor!, returning 0-based
;;;     (row, col) so the UI can reclaim the prompt position after a program.

(require (only-in tui update-cursor! flush!)
         "../os/linux/termios.rkt"
         "terminal.rkt")

(provide
 make-terminal-lease
 lease-released?
 lease-release! lease-acquire! lease-run!
 lease-query-cursor!)

(struct terminal-lease (terminal raw-state cooked-state released?) #:mutable)

(define (lease-released? l) (terminal-lease-released? l))

(define (make-terminal-lease term)
  (unless (terminal-state? term)
    (error 'make-terminal-lease "expected terminal-state"))
  (terminal-lease term
                  (terminal-raw-state term)
                  (terminal-cooked-state term)
                  #f))

(define (lease-release! l)
  (unless (terminal-lease-released? l)
    (define term (terminal-lease-terminal l))
    (flush!)
    (terminal-pause-features! term)
    (apply-termios-state! (terminal-lease-cooked-state l))
    (set-terminal-lease-released?! l #t))
  (void))

(define (lease-acquire! l)
  (when (terminal-lease-released? l)
    (define term (terminal-lease-terminal l))
    (apply-termios-state! (terminal-lease-raw-state l))
    (set-terminal-lease-released?! l #f)
    (terminal-resume-features! term))
  (void))

(define (lease-run! l thunk)
  (lease-release! l)
  (define result
    (with-handlers
        ([(λ (_) #t) (λ (e)
                       (lease-acquire! l)
                       (raise e))])
      (call-with-values thunk (λ vals (cons #t vals)))))
  (lease-acquire! l)
  (apply values (cdr result)))

;; Query cursor via DSR (CSI 6n) using racket-tui's update-cursor!.
;; Returns (values ok row col) with 0-based coordinates.
(define (lease-query-cursor! l)
  (when (terminal-lease-released? l)
    (error 'lease-query-cursor! "cannot query cursor while lease is released"))
  (flush!)
  (with-handlers
      ([exn? (λ (e) (values #f #f #f))])
    (define-values (row col) (update-cursor!))
    (values #t (sub1 row) (sub1 col))))
