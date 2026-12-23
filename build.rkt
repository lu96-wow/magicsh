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
              "demo/tui-demo.rkt"
              "demo/debug-replay.rkt")
            (rkt-files-in "tests")))
  (apply run! raco-exe "make" targets))

(define (test-unit)
  (run! raco-exe "test" "tests"))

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
