#lang racket

;;; rebuild/magicsh/posix/getopts.rkt
;;;
;;; Pure POSIX getopts option-string parsing/evaluation.  Runtime cursor state
;;; lives in immutable runtime-env shell-state via posix/state.rkt.

(require racket/string
         "../env/shell-state.rkt"
         "state.rkt")

(provide
 getopts-optstring-has?
 getopts-needs-arg?
 getopts-advance
 getopts-evaluate
 runtime-env-getopts-cursor
 runtime-env-with-getopts-cursor)

(define (getopts-optstring-has? optstring ch)
  (for/or ([c (in-string (if (string-prefix? optstring ":")
                             (substring optstring 1)
                             optstring))])
    (char=? c ch)))

(define (getopts-needs-arg? optstring ch)
  (define body (if (string-prefix? optstring ":")
                   (substring optstring 1)
                   optstring))
  (let loop ([i 0])
    (cond
      [(>= i (string-length body)) #f]
      [(char=? (string-ref body i) ch)
       (and (< (add1 i) (string-length body))
            (char=? (string-ref body (add1 i)) #\:))]
      [else (loop (add1 i))])))

(define (getopts-advance arg pos optind)
  (if (< (add1 pos) (string-length arg))
      (values optind (add1 pos))
      (values (add1 optind) 0)))

;; Returns (values status assigns unsets next-optind next-offset error-message).
(define (getopts-evaluate optstring var-name args optind offset)
  (define silent? (string-prefix? optstring ":"))
  (cond
    [(> optind (length args))
     (values 1 '() '() optind offset #f)]
    [else
     (define arg (list-ref args (sub1 optind)))
     (cond
       [(and (= offset 0) (string=? arg "--"))
        (values 1 '() '() (add1 optind) 0 #f)]
       [(or (not (string-prefix? arg "-")) (string=? arg "-"))
        (values 1 '() '() optind offset #f)]
       [else
        (define pos (add1 offset))
        (cond
          [(>= pos (string-length arg))
           (values 1 '() '() (add1 optind) 0 #f)]
          [else
           (define ch (string-ref arg pos))
           (cond
             [(getopts-optstring-has? optstring ch)
              (cond
                [(getopts-needs-arg? optstring ch)
                 (cond
                   [(< (add1 pos) (string-length arg))
                    (values 0
                            (list (cons var-name (string ch))
                                  (cons "OPTARG" (substring arg (add1 pos))))
                            '()
                            (add1 optind) 0 #f)]
                   [(< optind (length args))
                    (values 0
                            (list (cons var-name (string ch))
                                  (cons "OPTARG" (list-ref args optind)))
                            '()
                            (+ optind 2) 0 #f)]
                   [silent?
                    (values 0
                            (list (cons var-name ":")
                                  (cons "OPTARG" (string ch)))
                            '()
                            optind 0 #f)]
                   [else
                    (values 0
                            (list (cons var-name "?"))
                            '("OPTARG")
                            optind 0
                            (format "getopts: option requires an argument -- ~a"
                                    ch))])]
                [else
                 (define-values (next-ind next-off)
                   (getopts-advance arg pos optind))
                 (values 0
                         (list (cons var-name (string ch)))
                         '("OPTARG")
                         next-ind next-off #f)])]
             [silent?
              (define-values (next-ind next-off)
                (getopts-advance arg pos optind))
              (values 0
                      (list (cons var-name "?")
                            (cons "OPTARG" (string ch)))
                      '()
                      next-ind next-off #f)]
             [else
              (define-values (next-ind next-off)
                (getopts-advance arg pos optind))
              (values 0
                      (list (cons var-name "?"))
                      '("OPTARG")
                      next-ind next-off
                      (format "getopts: illegal option -- ~a" ch))])])])]))
