#lang racket

;;; rebuild/magicsh/posix/umask.rkt
;;;
;;; Pure POSIX umask octal/symbolic parsing and formatting helpers.

(require racket/string)

(provide
 parse-octal-umask
 parse-symbolic-umask
 umask-symbolic-string
 format-umask)

(define (parse-octal-umask s)
  (and (regexp-match? #px"^[0-7]{1,4}$" s)
       (string->number s 8)))

(define (umask-symbolic-string mask)
  (define allowed (bitwise-and #o777 (bitwise-not mask)))
  (define (who-chars rbit wbit xbit)
    (apply string
           (append
            (if (not (zero? (bitwise-and allowed rbit))) (list #\r) '())
            (if (not (zero? (bitwise-and allowed wbit))) (list #\w) '())
            (if (not (zero? (bitwise-and allowed xbit))) (list #\x) '()))))
  (format "u=~a,g=~a,o=~a"
          (who-chars #o400 #o200 #o100)
          (who-chars #o040 #o020 #o010)
          (who-chars #o004 #o002 #o001)))

(define (parse-symbolic-umask text current-mask)
  ;; Compute allowed permissions (0777 & ~mask), apply chmod-like clauses, then
  ;; turn the result back into a creation mask.
  (define allowed
    (for/fold ([allowed (bitwise-and #o777 (bitwise-not current-mask))])
              ([clause (in-list (string-split text "," #:trim? #f))])
      (define m (regexp-match #px"^([ugoa]*)([-+=])([rwxXst]*)$" clause))
      (unless m
        (error 'umask "invalid symbolic mode: ~a" text))
      (define who-str (cadr m))
      (define op (caddr m))
      (define perm-str (cadddr m))
      (define who (if (string=? who-str "") "a" who-str))
      (define who-mask
        (for/fold ([m 0]) ([ch (in-string who)])
          (bitwise-ior
           m
           (case ch
             [(#\u) #o700]
             [(#\g) #o070]
             [(#\o) #o007]
             [(#\a) #o777]
             [else 0]))))
      (define base-perms
        (for/fold ([p 0]) ([ch (in-string perm-str)])
          (bitwise-ior
           p
           (case ch
             [(#\r) #o444]
             [(#\w) #o222]
             [(#\x #\X) #o111]
             [else 0]))))
      (define perms (bitwise-and (bitwise-and base-perms who-mask) #o777))
      (case op
        [(#\+) (bitwise-ior allowed perms)]
        [(#\-) (bitwise-and allowed (bitwise-not perms))]
        [(#\=)
         (define cleared (bitwise-and allowed (bitwise-not who-mask)))
         (bitwise-ior cleared perms)]
        [else allowed])))
  (bitwise-and #o777 (bitwise-not allowed)))

(define (format-umask mask)
  (define s (number->string mask 8))
  (string-append (make-string (max 0 (- 4 (string-length s))) #\0) s))
