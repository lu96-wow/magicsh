#lang racket

;;; magicsh - s-expression spec redirection composition

(require racket/list
         "spec.rkt")

(provide sh-redirect)

(define (subsequent-output-kind kind)
  (if (eq? kind 'out) 'append kind))

;; Apply one job-level redirection to a spec; returns (values spec* used?).
;; used? tracks whether an earlier leaf in a compound job already consumed
;; the shared output file, so later leaves append instead of truncating again.
(define (redirect-spec* spec fd kind target first?)
  (define kind* (if (and (not first?) (memv fd '(1 2)))
                    (subsequent-output-kind kind)
                    kind))
  (cond
    [(sh-cmd-spec? spec)
     (values (struct-copy sh-cmd-spec spec
                          [redirs (append (sh-cmd-spec-redirs spec)
                                          (list (sh-redir kind* fd target)))])
             #t)]
    [(sh-invocation-spec? spec)
     (values (struct-copy sh-invocation-spec spec
                          [redirs (append (sh-invocation-spec-redirs spec)
                                          (list (sh-redir kind* fd target)))])
             #t)]
    [(sh-pipe-spec? spec)
     (define stages (sh-pipe-spec-stages spec))
     (define n (length stages))
     (cond
       [(= fd 0)
        (define-values (s0 used0)
          (redirect-spec* (car stages) fd kind target first?))
        (values (sh-pipe-spec (cons s0 (cdr stages))) used0)]
       [(= fd 1)
        (define-values (rev used)
          (for/fold ([acc '()] [used first?])
                    ([s (in-list (reverse stages))])
            (if (null? acc)
                (let-values ([(s* u*) (redirect-spec* s fd kind target used)])
                  (values (cons s* acc) (or used u*)))
                (values (cons s acc) used))))
        (values (sh-pipe-spec rev) used)]
       [else
        (define-values (rev used)
          (for/fold ([acc '()] [used? (not first?)])
                    ([s (in-list stages)])
            (define-values (s* u*) (redirect-spec* s fd kind target (not used?)))
            (values (cons s* acc) (or used? u*))))
        (values (sh-pipe-spec (reverse rev)) used)])]
    [(sh-and-spec? spec)
     (define-values (specs* used)
       (for/fold ([acc '()] [used? (not first?)])
                 ([s (in-list (sh-and-spec-specs spec))])
         (define-values (s* u*) (redirect-spec* s fd kind target (not used?)))
         (values (cons s* acc) (or used? u*))))
     (values (sh-and-spec (reverse specs*)) used)]
    [(sh-or-spec? spec)
     (define-values (specs* used)
       (for/fold ([acc '()] [used? (not first?)])
                 ([s (in-list (sh-or-spec-specs spec))])
         (define-values (s* u*) (redirect-spec* s fd kind target (not used?)))
         (values (cons s* acc) (or used? u*))))
     (values (sh-or-spec (reverse specs*)) used)]
    [(sh-seq-spec? spec)
     (define-values (specs* used)
       (for/fold ([acc '()] [used? (not first?)])
                 ([s (in-list (sh-seq-spec-specs spec))])
         (define-values (s* u*) (redirect-spec* s fd kind target (not used?)))
         (values (cons s* acc) (or used? u*))))
     (values (sh-seq-spec (reverse specs*)) used)]
    [else
     (error 'sh-redirect "not a shell spec: ~a" spec)]))

(define (sh-redirect spec fd kind target)
  (unless (sh-spec? spec)
    (error 'sh-redirect "expected shell spec, got: ~a" spec))
  (set! spec (normalize-spec spec))
  (unless (and (exact-nonnegative-integer? fd) (memv fd '(0 1 2))
               (memq kind '(in out append dup)))
    (error 'sh-redirect "invalid redirection fd/kind"))
  (unless (if (eq? kind 'dup)
              (exact-nonnegative-integer? target)
              (string? target))
    (error 'sh-redirect "invalid redirection target"))
  (define-values (spec* _used)
    (redirect-spec* spec fd kind target #t))
  spec*)
