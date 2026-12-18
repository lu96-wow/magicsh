#lang racket

;;; magicsh - executable resolution, path resolution, external redirections

(require racket/string
         racket/file
         "../state.rkt"
         "../syntax/ast.rkt"
         "../../os/linux/process.rkt"
         "../../os/linux/fd.rkt")

(provide resolve-executable resolve-arg-path add-external-redirs!)

(define (executable-file? p)
  (and (file-exists? p) (not (directory-exists? p))))

(define (resolve-executable cmd st)
  (cond
    [(string-contains? cmd "/")
     (define p (path->complete-path cmd (shell-state-cwd st)))
     (and (executable-file? p) (path->string p))]
    [else
     (define path-env
       (or (shell-state-ref st "PATH") "/usr/local/bin:/usr/bin:/bin"))
     (let loop ([dirs (string-split path-env ":" #:trim? #f)])
       (cond
         [(null? dirs) #f]
         [(string=? (car dirs) "") (loop (cdr dirs))]
         [else
          (define p (build-path (car dirs) cmd))
          (if (executable-file? p)
              (path->string p)
              (loop (cdr dirs)))]))]))

(define (resolve-arg-path cwd p)
  (if (absolute-path? p) p (build-path cwd p)))

(define (add-external-redirs! fa redirs)
  (for ([r (in-list redirs)])
    (define kind (car r))
    (define fd (cadr r))
    (define val (caddr r))
    (unless (and (exact-nonnegative-integer? fd) (>= fd 0))
      (error 'magicsh "invalid fd ~a" fd))
    (case kind
      [(in)
       (file-actions-addopen! fa fd val O_RDONLY 0)]
      [(inout)
       (file-actions-addopen! fa fd val (bitwise-ior O_RDWR O_CREAT) #o666)]
      [(out append)
       (define flags
         (bitwise-ior O_WRONLY O_CREAT
                      (if (eq? kind 'append) O_APPEND O_TRUNC)))
       (file-actions-addopen! fa fd val flags #o666)]
      [(dup)
       (cond
         [(and (exact-integer? val) (= val -1))
          (file-actions-addclose! fa fd)]
         [(and (exact-nonnegative-integer? val) (>= val 0))
          (file-actions-adddup2! fa val fd)]
         [else
          (error 'magicsh "unsupported fd dup target ~a" val)])])))
