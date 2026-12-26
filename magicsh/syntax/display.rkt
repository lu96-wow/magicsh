#lang racket

;;; magicsh/syntax/display.rkt - readable display strings for shell surface syntax / pipelines

(require racket/list
         racket/string
         "../ast/model.rkt")

(provide
 stage-command->display
 pipeline->display
 command-line->display)

;; ── pipeline / command display helpers ────────────────────────────────

(define (word-token->display wt)
  (string-join
   (for/list ([p (in-list (word-token-pieces wt))])
     (cond
       [(lit? p) (lit-text p)]
       [(var? p) (string-append "$" (var-name p))]
       [(cmdsub? p) (string-append "$(" (cmdsub-source p) ")")]
       [(param? p)
        (define op (param-op p))
        (define name (param-name p))
        (define operand (param-operand p))
        (define operand-text
          (cond
            [(word-token? operand) (word-token->display operand)]
            [(string? operand) operand]
            [else ""]))
        (string-append
         "${"
         (case op
           [(length) (string-append "#" name)]
           [(ref) name]
           [(trim-prefix) (string-append name "#" operand-text)]
           [(trim-prefix-long) (string-append name "##" operand-text)]
           [(trim-suffix) (string-append name "%" operand-text)]
           [(trim-suffix-long) (string-append name "%%" operand-text)]
           [(substring) (string-append name ":" operand-text)]
           [else (string-append name (symbol->string op) operand-text)])
         "}")]
       [(arith-exp? p) (string-append "$((" (arith-exp-source p) "))")]
       [else ""]))
   ""))

(define (redir->display r)
  (define kind (redir-kind r))
  (define fd (redir-fd r))
  (cond
    [(eq? kind 'dup)
     (define t (redir-target r))
     (format "~a>&~a" fd
             (cond
               [(word-token? t) (word-token->display t)]
               [(and (exact-integer? t) (= t -1)) "-"]
               [else t]))]
    [(eq? kind 'heredoc)
     (format "~a<< ~a" fd
             (let ([t (redir-target r)])
               (cond
                 [(heredoc-body? t) (word-token->display (heredoc-body-parts t))]
                 [(word-token? t) (word-token->display t)]
                 [else t])))]
    [(eq? kind 'herestring)
     (format "~a<<< ~a" fd (word-token->display (redir-target r)))]
    [else
     (define op (case kind
                  [(in) "<"]
                  [(inout) "<>"]
                  [(append) ">>"]
                  [(clobber) ">|"]
                  [else ">"]))
     (define prefix
       (if (and (= fd 1) (memq kind '(out clobber append))) "" (number->string fd)))
     (format "~a~a ~a" prefix op
             (word-token->display (redir-target r)))]))

(define (simple-command->display cmd)
  (string-join
   (append (if (simple-command-negated? cmd) (list "!") '())
           (for/list ([a (in-list (simple-command-assignments cmd))])
             (format "~a=~a" (car a) (word-token->display (cdr a))))
           (map word-token->display (simple-command-words cmd))
           (map redir->display (simple-command-redirs cmd)))
   " "))

(define (direct-command->display cmd)
  (string-join
   (append (cons (direct-command-name cmd) (direct-command-args cmd))
           (map redir->display (direct-command-redirs cmd)))
   " "))

(define (command-line->display cl)
  (define items (command-line-items cl))
  (define body
    (let loop ([its items] [acc '()])
      (cond
        [(null? its) (string-join (reverse acc) " ")]
        [else
         (define conn (caar its))
         (define pstr (pipeline->display (cdar its)))
         (define prefix (case conn
                          [(and) "&& "]
                          [(or) "|| "]
                          [else ""]))
         (loop (cdr its) (cons (string-append prefix pstr) acc))])))
  (if (command-line-background? cl)
      (string-append body " &")
      body))

(define (compound-command->display cmd)
  (define group? (eq? (compound-command-kind cmd) 'group))
  (define open (if group? "{" "("))
  (define close (if group? "}" ")"))
  (string-append
   (if (compound-command-negated? cmd) "! " "")
   open " "
   (string-join (map command-line->display (compound-command-lines cmd)) "; ")
   " " close
   (string-join
    (for/list ([r (in-list (compound-command-redirs cmd))])
      (string-append " " (redir->display r)))
    "")))

(define (lines->display lines)
  (string-join (map command-line->display lines) "; "))

(define (if-command->display cmd)
  (define branches
    (for/list ([b (in-list (if-command-branches cmd))]
               [i (in-naturals)])
      (format "~a ~a; then ~a"
              (if (= i 0) "if" "elif")
              (lines->display (car b))
              (lines->display (cdr b)))))
  (string-append
   (if (if-command-negated? cmd) "! " "")
   (string-join
    (append branches
            (if (if-command-else-lines cmd)
                (list (string-append "else "
                                     (lines->display (if-command-else-lines cmd))))
                '())
            (list "fi"))
    "; ")))

(define (for-command->display cmd)
  (define words (for-command-words cmd))
  (string-append
   (if (for-command-negated? cmd) "! " "")
   "for " (for-command-var cmd)
   (if (eq? words 'default)
       ""
       (string-append " in "
                      (string-join (map word-token->display words) " ")))
   "; do " (lines->display (for-command-body cmd)) "; done"))

(define (while-command->display cmd)
  (string-append
   (if (while-command-negated? cmd) "! " "")
   (symbol->string (while-command-kind cmd)) " "
   (lines->display (while-command-condition cmd))
   "; do " (lines->display (while-command-body cmd)) "; done"))

(define (case-command->display cmd)
  (define clauses
    (for/list ([cl (in-list (case-command-clauses cmd))])
      (format "~a) ~a"
              (string-join (map word-token->display (car cl)) "|")
              (lines->display (cdr cl)))))
  (string-append
   (if (case-command-negated? cmd) "! " "")
   "case " (word-token->display (case-command-word cmd))
   " in " (string-join clauses " ;; ") " esac"))

(define (function-def->display cmd)
  (format "~a() ~a"
          (function-def-name cmd)
          (stage-command->display (function-def-body cmd))))

(define (arith-command->display cmd)
  (string-append
   (if (arith-command-negated? cmd) "! " "")
   "(( " (arith-command-source cmd) " ))"
   (string-join
    (for/list ([r (in-list (arith-command-redirs cmd))])
      (string-append " " (redir->display r)))
    "")))

(define (arith-for-command->display cmd)
  (string-append
   (if (arith-for-command-negated? cmd) "! " "")
   "for ((" (arith-for-command-init cmd) "; "
   (arith-for-command-cond cmd) "; "
   (arith-for-command-update cmd) ")); do "
   (lines->display (arith-for-command-body cmd)) "; done"))

(define (stage-command->display cmd)
  (cond
    [(arith-command? cmd) (arith-command->display cmd)]
    [(arith-for-command? cmd) (arith-for-command->display cmd)]
    [(direct-command? cmd) (direct-command->display cmd)]
    [(compound-command? cmd) (compound-command->display cmd)]
    [(if-command? cmd) (if-command->display cmd)]
    [(for-command? cmd) (for-command->display cmd)]
    [(while-command? cmd) (while-command->display cmd)]
    [(case-command? cmd) (case-command->display cmd)]
    [(function-def? cmd) (function-def->display cmd)]
    [else (simple-command->display cmd)]))

(define (pipeline->display pl)
  (define cmds (pipeline-commands pl))
  (define pipes (pipeline-stderr-pipes pl))
  (let loop ([cs cmds] [ps pipes] [acc '()])
    (cond
      [(null? cs) (string-join (reverse acc) "")]
      [(null? (cdr cs))
       (loop (cdr cs) ps (cons (stage-command->display (car cs)) acc))]
      [else
       (define sep (if (and (pair? ps) (car ps)) " |& " " | "))
       (loop (cdr cs) (if (pair? ps) (cdr ps) '())
             (cons sep (cons (stage-command->display (car cs)) acc)))])))
