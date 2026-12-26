#lang racket

;;; build.rkt - project build/test/run entry point (no make required)
;;;
;;; Usage:
;;;   racket build.rkt compile
;;;   racket build.rkt test
;;;   racket build.rkt test-unit
;;;   racket build.rkt run
;;;   racket build.rkt run-repl
;;;   racket build.rkt run-tui-demo
;;;   racket build.rkt debug-tui-demo
;;;   racket build.rkt clean

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/string
         racket/system)

(define project-dir
  (path-only
   (path->complete-path
    (variable-reference->module-source (#%variable-reference)))))

(define racket-exe
  (or (find-executable-path (path->string (find-system-path 'exec-file)))
      (find-executable-path "racket")
      "racket"))

;; Test runner limits (fixed, intentionally not CLI parameters).
(define test-child-timeout-ms 20000)
(define test-total-timeout-ms 200000)
(define test-max-jobs (max 1 (processor-count)))
(define test-poll-interval-ms 25)

(define raco-exe
  (or (find-executable-path "raco")
      (let ([sibling (build-path (path-only (path->complete-path racket-exe))
                                 "raco")])
        (and (file-exists? sibling) sibling))
      (error 'build "cannot find raco executable")))

(define (run! exe . args)
  (parameterize ([current-directory project-dir])
    (define code (apply system*/exit-code exe args))
    (unless (zero? code)
      (exit code))))

(define (display-file f)
  (cond
    [(not f) "<run>"]
    [(path? f) (path->string f)]
    [else (format "~a" f)]))

(define (rkt-files-in dir)
  (define full (build-path project-dir dir))
  (define names
    (sort
     (for/list ([p (in-list (directory-list full))]
                #:when (and (regexp-match? #rx"\\.rkt$" (path->string p))
                            (file-exists? (build-path full p))))
       (path->string p))
     string<?))
  (for/list ([name (in-list names)])
    (string-append dir "/" name)))

(define (compile-all)
  (define targets
    (append '("demo.rkt"
              "repl.rkt"
              "magicsh/docs/helper-main.rkt"
              "magicsh/exec/worker-main.rkt"
              "demo/tui-demo.rkt"
              "demo/debug-replay.rkt")
            (rkt-files-in "tests")))
  (apply run! raco-exe "make" "-j" (number->string test-max-jobs) targets))

(struct test-job (file out proc start-ms) #:transparent)
(struct test-result (file exit-code output timeout-reason elapsed-ms) #:transparent)

(define (test-unit)
  (define test-files (rkt-files-in "tests"))
  (define temp-dir
    (make-temporary-file "magicsh-test-run-~a" 'directory))
  (define out-counter 0)
  (define (next-out-path)
    (set! out-counter (add1 out-counter))
    (build-path temp-dir (format "child-~a.out" out-counter)))
  (define (read-text path)
    (if (file-exists? path)
        (with-handlers ([exn? (λ (_) "")])
          (file->string path))
        ""))
  (define (kill-job! job)
    (with-handlers ([exn? void])
      (subprocess-kill (test-job-proc job) #t))
    (with-handlers ([exn? void])
      (subprocess-wait (test-job-proc job))))
  (define (result-for job exit-code timeout-reason start-ms)
    (test-result (test-job-file job)
                 exit-code
                 (read-text (test-job-out job))
                 timeout-reason
                 (- (current-inexact-milliseconds) start-ms)))
  (define (start-job file)
    (define out-path (next-out-path))
    (define out (open-output-file out-path #:exists 'truncate/replace))
    (define-values (proc _stdout stdin _stderr)
      (parameterize ([current-directory project-dir])
        (subprocess out #f out raco-exe "test" "-q" "--direct" file)))
    (close-output-port out)
    (when (and stdin (output-port? stdin))
      (with-handlers ([exn? void]) (close-output-port stdin)))
    (test-job file out-path proc (current-inexact-milliseconds)))
  (define total-start (current-inexact-milliseconds))
  (define results
    (dynamic-wind
      void
      (λ ()
        (let loop ([pending test-files]
                   [running '()]
                   [done '()]
                   [total-timed-out? #f])
          (define now (current-inexact-milliseconds))
          (define total-expired?
            (and (not total-timed-out?)
                 (>= (- now total-start) test-total-timeout-ms)))
          ;; Kill everything still running if the overall budget expired.
          (define-values (running* done* total-expired?*)
            (if total-expired?
                (values '()
                        (append
                         (for/list ([j (in-list running)])
                           (kill-job! j)
                           (result-for j 'timeout 'total
                                       (test-job-start-ms j)))
                         done)
                        #t)
                (values running done total-timed-out?)))
          ;; Poll running children: reap finished ones, kill per-child timeouts.
          (define-values (still-running finished)
            (for/fold ([rs '()] [fs '()]) ([j (in-list running*)])
              (define status (subprocess-status (test-job-proc j)))
              (cond
                [(eq? status 'running)
                 (if (>= (- now (test-job-start-ms j))
                         test-child-timeout-ms)
                     (begin
                       (kill-job! j)
                       (values rs
                               (cons (result-for j 'timeout 'child
                                                 (test-job-start-ms j))
                                     fs)))
                     (values (cons j rs) fs))]
                [else
                 (with-handlers ([exn? void])
                   (subprocess-wait (test-job-proc j)))
                 (values rs
                         (cons (result-for j status #f
                                           (test-job-start-ms j))
                               fs))])))
          (define done** (append finished done*))
          ;; Launch more jobs up to the process limit.
          (define-values (pending* running**)
            (let launch ([ps pending] [rs still-running])
              (if (and (not total-expired?*)
                       (pair? ps)
                       (< (length rs) test-max-jobs))
                  (let ([j (start-job (car ps))])
                    (displayln (format "raco test: (file ~s)" (car ps)))
                    (flush-output)
                    (launch (cdr ps) (cons j rs)))
                  (values ps rs))))
          (cond
            [(and (null? pending*) (null? running**))
             (if total-expired?*
                 (append (list (test-result #f 'timeout "" 'total test-total-timeout-ms))
                         done**)
                 done**)]
            [(and total-expired?* (null? running**))
             (append (list (test-result #f 'timeout "" 'total test-total-timeout-ms))
                     done**)]
            [else
             (sleep (/ test-poll-interval-ms 1000.0))
             (loop pending* running** done** total-expired?*)])))
      (λ ()
        (with-handlers ([exn? void])
          (delete-directory/files temp-dir)))))
  (define ordered
    (sort results
          string<?
          #:key (λ (r) (display-file (test-result-file r)))))
  (define failed? #f)
  (for ([r (in-list ordered)])
    (define file (test-result-file r))
    (define output (test-result-output r))
    (when file
      (unless (string=? output "")
        (display output)
        (unless (string-suffix? output "\n") (newline))))
    (define reason (test-result-timeout-reason r))
    (cond
      [reason
       (set! failed? #t)
       (if (eq? reason 'child)
           (eprintf "magicsh: test timed out after ~a ms: ~a\n"
                    test-child-timeout-ms (display-file file))
           (eprintf "magicsh: total test timeout after ~a ms\n"
                    test-total-timeout-ms))
       (flush-output (current-error-port))]
      [(not (equal? (test-result-exit-code r) 0))
       (set! failed? #t)
       (eprintf "magicsh: test failed (exit ~s): ~a\n"
                (test-result-exit-code r)
                (display-file file))
       (flush-output (current-error-port))]))
  (when failed?
    (exit 1)))

(define (test-all)
  (compile-all)
  (test-unit))

(define (all-compiled-dirs dir)
  (append*
   (for/list ([entry (in-list (directory-list dir))]
              #:unless (member (path->string entry)
                               '("." ".." ".git")))
     (define p (build-path dir entry))
     (cond
       [(not (directory-exists? p)) '()]
       [(string=? (path->string entry) "compiled") (list p)]
       [else (all-compiled-dirs p)]))))

(define (clean)
  (for ([d (in-list (all-compiled-dirs project-dir))])
    (when (directory-exists? d)
      (with-handlers ([exn? void])
        (delete-directory/files d)))))

(define (usage)
  (displayln "usage: racket build.rkt <compile|test|test-unit|run|run-repl|run-tui-demo|debug-tui-demo|clean>"))

(define (main args)
  (cond
    [(equal? args '("compile")) (compile-all)]
    [(equal? args '("test")) (test-all)]
    [(equal? args '("test-unit")) (test-unit)]
    [(equal? args '("run")) (run! racket-exe "demo.rkt")]
    [(equal? args '("run-repl")) (run! racket-exe "repl.rkt")]
    [(equal? args '("run-tui-demo")) (run! racket-exe "demo/tui-demo.rkt")]
    [(equal? args '("debug-tui-demo")) (run! racket-exe "demo/debug-replay.rkt")]
    [(equal? args '("clean")) (clean)]
    [else
     (usage)
     (exit 1)]))

(module+ main
  (main (vector->list (current-command-line-arguments))))
