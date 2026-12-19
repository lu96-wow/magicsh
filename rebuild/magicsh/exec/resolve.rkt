#lang racket

;;; rebuild/magicsh/exec/resolve.rkt - executable/path resolution helpers

(require racket/string
         racket/path)

(provide resolve-executable resolve-arg-path)

(define (executable-file? p)
  (and (file-exists? p)
       (not (directory-exists? p))
       (with-handlers ([exn? (λ (e) #f)])
         (and (member 'execute (file-or-directory-permissions p)) #t))))

(define (resolve-executable program env cwd)
  (cond
    [(string-contains? program "/")
     (define p (path->complete-path program cwd))
     (and (executable-file? p) (path->string p))]
    [else
     (define path-env
       (or (hash-ref env "PATH" #f) "/usr/local/bin:/usr/bin:/bin"))
     (let loop ([dirs (string-split path-env ":" #:trim? #f)])
       (cond
         [(null? dirs) #f]
         [(string=? (car dirs) "") (loop (cdr dirs))]
         [else
          (define p (build-path (car dirs) program))
          (if (executable-file? p)
              (path->string p)
              (loop (cdr dirs)))]))]))

(define (resolve-arg-path cwd p)
  (if (absolute-path? p) p (build-path cwd p)))
