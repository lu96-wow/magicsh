#lang racket

;;; magicsh - evaluate s-exp source in a persistent namespace

(require "../command.rkt"
         "../control.rkt"
         "../../global-state.rkt"
         "../registry.rkt"
         "../signals.rkt"
         "namespace.rkt"
         "status.rkt"
         "spec.rkt"
         "api.rkt")

(provide sexp-evaluator-eval!)

;; Command/spec values are lazy data.  Only explicit APIs (sh-run, sh-run/i,
;; sh-start, ...) execute them; a bare command value reaching the top level is
;; reported with a hint instead of being auto-executed.
(define (shell-spec-value? v)
  (or (command-invocation? v)
      (sh-cmd-spec? v)
      (sh-invocation-spec? v)
      (sh-pipe-spec? v)
      (sh-and-spec? v)
      (sh-or-spec? v)
      (sh-seq-spec? v)
      (command? v)
      (external-command? v)))

(define (shell-spec-display v)
  (with-handlers ([exn? (λ (e) (format "~s" v))])
    (spec->display (normalize-spec v))))

(define (print-not-executed-hint err v)
  (parameterize ([current-error-port err])
    (fprintf err "; command not executed: ~a (wrap with (sh-run ...))\n"
             (shell-spec-display v))
    (flush-output err)))

(define (read-all-forms source in-name)
  (define in (open-input-string source))
  (parameterize ([read-accept-reader #t])
    (let loop ([acc '()])
      (define v (read in))
      (if (eof-object? v)
          (reverse acc)
          (loop (cons v acc))))))

(define (status-struct->exit-code v)
  ;; The evaluation namespace may hold a separately-instantiated sh-status
  ;; struct type, so compare the struct type name rather than identity.
  (and (struct? v)
       (let ([vec (struct->vector v)])
         (and (>= (vector-length vec) 3)
              (eq? (vector-ref vec 0) 'struct:sh-status)
              (let ([kind (vector-ref vec 1)]
                    [val (vector-ref vec 2)])
                (and (memq kind '(ok failed killed stopped running)) #t)
                (list (case kind
                        [(ok running) 0]
                        [(failed) val]
                        [(killed stopped) (+ 128 val)]
                        [else 1])))))))

(define (print-eval-error err e)
  (parameterize ([current-error-port err])
    (display (if (exn? e)
                 (exn-message e)
                 (format "~a" e))
             err)
    (newline err)
    (flush-output err)))

(define (sync-work-path-var! ns)
  (namespace-set-variable-value! 'work-path (work-path) #f ns))

(define (propagate-work-path! ns old)
  (define v (with-handlers ([exn? (λ (e) #f)])
              (namespace-variable-value 'work-path #t (λ () #f) ns)))
  (when (and (string? v) (not (string=? v old)))
    (set-work-path! v)))

(define (sexp-evaluator-eval! ev source
                             #:in [in (current-input-port)]
                             #:out [out (current-output-port)]
                             #:err [err (current-error-port)]
                             #:status [status 0])
  (unless (sexp-evaluator? ev)
    (error 'sexp-evaluator-eval! "expected sexp-evaluator"))
  (define ns (sexp-evaluator-namespace ev))
  (define forms
    (with-handlers
        ([exn? (λ (e)
                 (print-eval-error err e)
                 'read-error)])
      (read-all-forms source "<magicsh-sexp>")))
  (cond
    [(eq? forms 'read-error) 1]
    [else
     (let loop ([forms forms] [st status])
       (cond
         [(null? forms) st]
         [else
          (define outcome
            (with-handlers
                ([shell-exit? (λ (e) (raise e))]
                 [shell-interrupted? (λ (e) (raise e))]
                 [shell-signaled? (λ (e) (raise e))]
                 [exn? (λ (e)
                         (print-eval-error err e)
                         (cons 'error 1))])
              (parameterize ([current-namespace ns]
                             [current-input-port in]
                             [current-output-port out]
                             [current-error-port err]
                             [current-shell-commands
                              (sexp-evaluator-commands ev)])
                (define wp-before (work-path))
                (sync-work-path-var! ns)
                (define v (eval (car forms) ns))
                (propagate-work-path! ns wp-before)
                (cond
                  [(shell-spec-value? v)
                   (print-not-executed-hint err v)
                   (cons 'ok st)]
                  [else
                   (define status-new
                     (let ([sc (status-struct->exit-code v)])
                       (if sc (car sc) st)))
                   ;; sh-status results update $?; do not pretty-print them as
                   ;; REPL noise (explicitly println/format to inspect one).
                   (unless (or (void? v) (status-struct->exit-code v))
                     (pretty-print v out)
                     (flush-output out))
                   (cons 'ok status-new)]))))
          (cond
            [(eq? (car outcome) 'error) (cdr outcome)]
            [else (loop (cdr forms) (cdr outcome))])]))]))
