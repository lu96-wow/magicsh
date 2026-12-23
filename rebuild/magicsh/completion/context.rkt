#lang racket

;;; rebuild/magicsh/completion/context.rkt
;;;
;;; Pure completion request construction: prefix extraction and a lightweight
;;; shell context analysis (command / argument / variable / redirection /
;;; assignment value).  Context analysis is intentionally separate from
;;; candidate providers so it can later be backed by the real shell parser.

(require racket/list
         racket/string
         "core.rkt")

(provide
 shell-delimiters
 sexp-delimiters
 completion-prefix-at
 shell-completion-context
 (struct-out shell-completion-context)
 completion-context-kind
 input-completion-request)

(define shell-delimiters
  (list #\space #\tab #\newline #\return
        #\; #\| #\& #\< #\> #\( #\) #\{ #\}
        #\[ #\] #\' #\" #\` #\=))

(define sexp-delimiters
  (list #\space #\tab #\newline #\return
        #\( #\) #\[ #\] #\{ #\}
        #\' #\" #\` #\, #\;))

(define (delimiter? mode ch)
  (if (eq? mode 'sexp)
      (and (memv ch sexp-delimiters) #t)
      (and (memv ch shell-delimiters) #t)))

;; Current word prefix ending at cursor char column `col` on `line`.
;; -> (values prefix start-column)
(define (completion-prefix-at line col mode)
  (define n (min (max 0 col) (string-length line)))
  (let loop ([i n])
    (cond
      [(zero? i) (values (substring line 0 n) 0)]
      [else
       (define ch (string-ref line (sub1 i)))
       (if (delimiter? mode ch)
           (values (substring line i n) i)
           (loop (sub1 i)))])))

;; ── shell context ─────────────────────────────────────────────────────

(struct shell-completion-context (kind) #:transparent)

(define (completion-context-kind ctx)
  (cond
    [(shell-completion-context? ctx) (shell-completion-context-kind ctx)]
    [(symbol? ctx) ctx]
    [else 'argument]))

(define assignment-rx #px"^[A-Za-z_][A-Za-z0-9_]*=")
(define redir-trailing-rx
  #px"(?:^|[\\s;|&(){}])(?:[0-9]*(?:<<-?|>>|<>|>\\||>&|<&|>|<))\\s*$")

(define (reset-operator? s)
  (member s '(";" "&&" "||" "|" "|&" "&" "(" ")" "{" "}")))

(define (intro-word? s)
  (member s '("if" "then" "elif" "else" "while" "until" "do" "!")))

;; Tiny tolerant scanner over text before the completion point.
(define (scan-shell-tokens text)
  (define n (string-length text))
  (let loop ([i 0] [cur '()] [tokens '()])
    (define (flush tokens*)
      (if (null? cur)
          tokens*
          (cons (list->string (reverse cur)) tokens*)))
    (cond
      [(>= i n)
       (reverse (flush tokens))]
      [else
       (define ch (string-ref text i))
       (define nx (and (< (add1 i) n) (string-ref text (add1 i))))
       (cond
         [(char-whitespace? ch)
          (loop (add1 i) '() (flush tokens))]
         [(char=? ch #\')
          ;; consume single-quoted chunk into current word
          (let q ([j (add1 i)] [acc cur])
            (cond
              [(>= j n) (loop n '() (flush (cons (list->string (reverse acc)) tokens)))]
              [(char=? (string-ref text j) #\')
               (loop (add1 j) acc tokens)]
              [else (q (add1 j) (cons (string-ref text j) acc))]))]
         [(char=? ch #\")
          (let q ([j (add1 i)] [acc cur])
            (cond
              [(>= j n) (loop n '() (flush (cons (list->string (reverse acc)) tokens)))]
              [(char=? (string-ref text j) #\")
               (loop (add1 j) acc tokens)]
              [(char=? (string-ref text j) #\\)
               (if (< (add1 j) n)
                   (q (+ j 2) (cons (string-ref text (add1 j)) acc))
                   (q (add1 j) acc))]
              [else (q (add1 j) (cons (string-ref text j) acc))]))]
         [(or (char=? ch #\;)
              (char=? ch #\|)
              (char=? ch #\&)
              (char=? ch #\()
              (char=? ch #\))
              (char=? ch #\{)
              (char=? ch #\}))
          (define op
            (cond
              [(and nx (char=? ch #\|) (char=? nx #\|)) "||"]
              [(and nx (char=? ch #\|) (char=? nx #\&)) "|&"]
              [(and nx (char=? ch #\&) (char=? nx #\&)) "&&"]
              [else (string ch)]))
          (loop (+ i (string-length op)) '() (cons op (flush tokens)))]
         [else
          (loop (add1 i) (cons ch cur) tokens)])])))

(define (command-position-before? before)
  (define tokens (scan-shell-tokens before))
  (let loop ([ts tokens] [cmd-pos? #t] [pending-redir? #f])
    (cond
      [(null? ts) cmd-pos?]
      [else
       (define t (car ts))
       (cond
         [pending-redir? (loop (cdr ts) cmd-pos? #f)]
         [(redir-op-token? t) (loop (cdr ts) cmd-pos? #t)]
         [(or (reset-operator? t) (intro-word? t))
          (loop (cdr ts) #t #f)]
         [(and cmd-pos? (regexp-match? assignment-rx t))
          (loop (cdr ts) #t #f)]
         [else (loop (cdr ts) #f #f)])])))

(define (redir-op-token? t)
  (regexp-match? #px"^[0-9]*(?:<<-?|>>|<>|>\\||>&|<&|>|<)$" t))

(define (parse-shell-context line-text prefix-start prefix)
  (define before (substring line-text 0 (min prefix-start (string-length line-text))))
  (cond
    [(string-prefix? prefix "$")
     (shell-completion-context 'variable)]
    [(regexp-match? redir-trailing-rx before)
     (shell-completion-context 'redirect-target)]
    [(and (> prefix-start 0)
          (char=? (string-ref line-text (sub1 prefix-start)) #\=))
     (shell-completion-context 'assignment-value)]
    [(command-position-before? before)
     (shell-completion-context 'command)]
    [else
     (shell-completion-context 'argument)]))

;; Build a completion-request from input view data.
;; For shell `${...}` completions, widen the prefix/replacement range back to
;; the `$` so the replacement covers `${...}` as a whole.
(define (input-completion-request mode text line col line-text source)
  (define-values (raw-prefix raw-start)
    (completion-prefix-at line-text col mode))
  (define-values (prefix replace-start)
    (cond
      [(and (eq? mode 'shell)
            (>= raw-start 2)
            (<= raw-start (string-length line-text))
            (char=? (string-ref line-text (sub1 raw-start)) #\{)
            (char=? (string-ref line-text (- raw-start 2)) #\$))
       (values (substring line-text (- raw-start 2) col) (- raw-start 2))]
      [else (values raw-prefix raw-start)]))
  (define context
    (if (eq? mode 'shell)
        (parse-shell-context line-text replace-start prefix)
        #f))
  (completion-request mode text line col prefix replace-start col context source))
