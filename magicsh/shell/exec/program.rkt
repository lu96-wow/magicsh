#lang racket

;;; magicsh - top-level shell program sequencing (&&/||/; and background &)

(require "../syntax/ast.rkt"
         "../syntax/parser.rkt"
         "../state.rkt"
         "../jobs/table.rkt"
         "../../os/linux/signal.rkt"
         "pipeline.rkt")

(provide execute-command-line! shell-run-program shell-run-source)

(define (execute-command-line! cl st top-io commands runtime)
  (define items (command-line-items cl))
  (if (command-line-background? cl)
      (let ()
        (unless (and (= (length items) 1)
                     (eq? (caar items) 'start))
          (error 'magicsh
                 "background command lists (&&/||/;) are not supported yet"))
        (define-values (st* status)
          (run-pipeline! (cdar items) st top-io commands runtime #t))
        st*)
      (let loop ([items items] [st st])
        (if (null? items)
            st
            (let* ([conn (caar items)]
                   [pl (cdar items)]
                   [status (shell-state-status st)]
                   [run?
                    (case conn
                      [(start) #t]
                      [(and) (zero? status)]
                      [(or) (not (zero? status))]
                      [else #f])])
              (if run?
                  (let-values ([(st* status*)
                                (run-pipeline! pl st top-io commands runtime #f)])
                    (loop (cdr items) st*))
                  (loop (cdr items) st)))))))

(define (shell-run-program st program top-io commands
                           [runtime (current-shell-runtime)])
  ;; All execution paths share the shell-owned signal policy: blocked async
  ;; signals delivered through signalfd, children reset via spawn attrs.
  (install-signal-policy!)
  (parameterize ([current-shell-runtime runtime])
    (define final
      (for/fold ([st st]) ([cl (in-list program)])
        (execute-command-line! cl st top-io commands runtime)))
    (values final (shell-state-status final))))

(define (shell-run-source st source top-io commands
                          [runtime (current-shell-runtime)])
  (define program (parse-shell source))
  (shell-run-program st program top-io commands runtime))
