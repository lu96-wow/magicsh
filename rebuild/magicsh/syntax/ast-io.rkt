#lang racket

;;; rebuild/magicsh/syntax/ast-io.rkt
;;;
;;; Serialization of parsed shell ASTs to/from plain s-expressions.  Used by
;;; config snapshots to store shell-function bodies without storing closures.

(require "ast.rkt")

(provide ast->sexpr sexpr->ast)

;; ── encode ────────────────────────────────────────────────────────────

(define (piece->sexpr p)
  (cond
    [(lit? p) `(lit ,(lit-text p) ,(lit-quoted? p))]
    [(var? p) `(var ,(var-name p) ,(var-split? p))]
    [(cmdsub? p) `(cmdsub ,(cmdsub-source p) ,(cmdsub-split? p))]
    [else (error 'ast->sexpr "unknown word piece: ~s" p)]))

(define (word-token->sexpr wt)
  `(word-token ,@(map piece->sexpr (word-token-pieces wt))))

(define (redir->sexpr r)
  `(redir ,(redir-kind r) ,(redir-fd r)
          ,(if (word-token? (redir-target r))
               `(target-word ,(word-token->sexpr (redir-target r)))
               `(target-value ,(redir-target r)))))

(define (assignments->sexpr assignments)
  (for/list ([a (in-list assignments)])
    `(assignment ,(car a) ,(word-token->sexpr (cdr a)))))

(define (lines->sexpr lines)
  `(lines ,@(map command-line->sexpr lines)))

(define (command-line->sexpr cl)
  `(command-line
    (items ,@(for/list ([it (in-list (command-line-items cl))])
               `(item ,(car it) ,(pipeline->sexpr (cdr it)))))
    (background ,(command-line-background? cl))))

(define (pipeline->sexpr pl)
  `(pipeline
    (commands ,@(map command->sexpr (pipeline-commands pl)))
    (stderr-pipes ,@(map (λ (b) (if b #t #f)) (pipeline-stderr-pipes pl)))))

(define (command->sexpr cmd)
  (cond
    [(simple-command? cmd)
     `(simple-command
       (words ,@(map word-token->sexpr (simple-command-words cmd)))
       (redirs ,@(map redir->sexpr (simple-command-redirs cmd)))
       (assignments ,@(assignments->sexpr (simple-command-assignments cmd)))
       (negated ,(simple-command-negated? cmd)))]
    [(compound-command? cmd)
     `(compound-command
       (kind ,(compound-command-kind cmd))
       (lines ,(lines->sexpr (compound-command-lines cmd)))
       (redirs ,@(map redir->sexpr (compound-command-redirs cmd)))
       (negated ,(compound-command-negated? cmd)))]
    [(if-command? cmd)
     `(if-command
       (branches
        ,@(for/list ([b (in-list (if-command-branches cmd))])
            `(branch
              (condition ,(lines->sexpr (car b)))
              (body ,(lines->sexpr (cdr b))))))
       (else-lines
        ,(if (if-command-else-lines cmd)
             `(some ,(lines->sexpr (if-command-else-lines cmd)))
             '(none)))
       (redirs ,@(map redir->sexpr (if-command-redirs cmd)))
       (negated ,(if-command-negated? cmd)))]
    [(for-command? cmd)
     `(for-command
       (var ,(for-command-var cmd))
       (words
        ,(if (eq? (for-command-words cmd) 'default)
             '(default)
             `(list ,@(map word-token->sexpr (for-command-words cmd)))))
       (body ,(lines->sexpr (for-command-body cmd)))
       (redirs ,@(map redir->sexpr (for-command-redirs cmd)))
       (negated ,(for-command-negated? cmd)))]
    [(while-command? cmd)
     `(while-command
       (kind ,(while-command-kind cmd))
       (condition ,(lines->sexpr (while-command-condition cmd)))
       (body ,(lines->sexpr (while-command-body cmd)))
       (redirs ,@(map redir->sexpr (while-command-redirs cmd)))
       (negated ,(while-command-negated? cmd)))]
    [(case-command? cmd)
     `(case-command
       (word ,(word-token->sexpr (case-command-word cmd)))
       (clauses
        ,@(for/list ([cl (in-list (case-command-clauses cmd))])
            `(clause
              (patterns ,@(map word-token->sexpr (car cl)))
              (body ,(lines->sexpr (cdr cl))))))
       (redirs ,@(map redir->sexpr (case-command-redirs cmd)))
       (negated ,(case-command-negated? cmd)))]
    [(function-def? cmd)
     `(function-def
       (name ,(function-def-name cmd))
       (body ,(command->sexpr (function-def-body cmd))))]
    [else
     (error 'ast->sexpr "unsupported AST node for serialization: ~s" cmd)]))

(define (ast->sexpr ast)
  (cond
    [(command-line? ast) (command-line->sexpr ast)]
    [(pipeline? ast) (pipeline->sexpr ast)]
    [(and (list? ast) (andmap command-line? ast))
     (lines->sexpr ast)]
    [else (command->sexpr ast)]))

;; ── decode ────────────────────────────────────────────────────────────

(define (tagged? v tag)
  (and (pair? v) (eq? (car v) tag)))

(define (fields v)
  (unless (pair? v) (error 'sexpr->ast "malformed node: ~s" v))
  (cdr v))

(define (field fields key [default-missing (void)])
  (define entry (assoc key fields))
  (cond
    [entry (cadr entry)]
    [(void? default-missing)
     (error 'sexpr->ast "missing field ~s in ~s" key fields)]
    [else default-missing]))

(define (list-field fields key)
  (define entry (assoc key fields))
  (unless entry
    (error 'sexpr->ast "missing field ~s in ~s" key fields))
  (cdr entry))

(define (sexpr->piece p)
  (cond
    [(tagged? p 'lit) (lit (cadr p) (caddr p))]
    [(tagged? p 'var) (var (cadr p) (caddr p))]
    [(tagged? p 'cmdsub) (cmdsub (cadr p) (caddr p))]
    [else (error 'sexpr->ast "unknown word piece: ~s" p)]))

(define (sexpr->word-token wt)
  (unless (and (tagged? wt 'word-token) (list? (cdr wt)))
    (error 'sexpr->ast "expected word-token: ~s" wt))
  (word-token (map sexpr->piece (cdr wt))))

(define (sexpr->redir r)
  (unless (tagged? r 'redir)
    (error 'sexpr->ast "expected redir: ~s" r))
  (define kind (cadr r))
  (define fd (caddr r))
  (define target-node (cadddr r))
  (define target
    (cond
      [(tagged? target-node 'target-word)
       (sexpr->word-token (cadr target-node))]
      [(tagged? target-node 'target-value)
       (cadr target-node)]
      [else (error 'sexpr->ast "bad redir target: ~s" target-node)]))
  (redir kind fd target))

(define (sexpr->assignments entries)
  (map (λ (a)
         (unless (tagged? a 'assignment)
           (error 'sexpr->ast "bad assignment: ~s" a))
         (cons (cadr a) (sexpr->word-token (caddr a))))
       entries))

(define (sexpr->lines node)
  (unless (tagged? node 'lines)
    (error 'sexpr->ast "expected lines: ~s" node))
  (map sexpr->command-line (cdr node)))

(define (sexpr->command-line cl)
  (unless (tagged? cl 'command-line)
    (error 'sexpr->ast "expected command-line: ~s" cl))
  (define fs (fields cl))
  (define items-node (list-field fs 'items))
  (define items
    (map (λ (it)
           (unless (tagged? it 'item)
             (error 'sexpr->ast "bad command-line item: ~s" it))
           (cons (cadr it) (sexpr->pipeline (caddr it))))
         items-node))
  (command-line items (field fs 'background)))

(define (sexpr->pipeline pl)
  (unless (tagged? pl 'pipeline)
    (error 'sexpr->ast "expected pipeline: ~s" pl))
  (define fs (fields pl))
  (define cmds-node (list-field fs 'commands))
  (define pipes-node (list-field fs 'stderr-pipes))
  (pipeline (map sexpr->command cmds-node)
            pipes-node))

(define (sexpr->command cmd)
  (cond
    [(not (pair? cmd)) (error 'sexpr->ast "expected command: ~s" cmd)]
    [else
     (case (car cmd)
       [(simple-command)
        (define fs (fields cmd))
        (simple-command
         (map sexpr->word-token (list-field fs 'words))
         (map sexpr->redir (list-field fs 'redirs))
         (sexpr->assignments (list-field fs 'assignments))
         (field fs 'negated))]
       [(compound-command)
        (define fs (fields cmd))
        (compound-command
         (field fs 'kind)
         (sexpr->lines (field fs 'lines))
         (map sexpr->redir (list-field fs 'redirs))
         (field fs 'negated))]
       [(if-command)
        (define fs (fields cmd))
        (define branches-node (list-field fs 'branches))
        (define branches
          (map (λ (b)
                 (unless (tagged? b 'branch)
                   (error 'sexpr->ast "bad if branch: ~s" b))
                 (define bfs (fields b))
                 (cons (sexpr->lines (field bfs 'condition))
                       (sexpr->lines (field bfs 'body))))
               branches-node))
        (define else-node (field fs 'else-lines))
        (define else-lines
          (cond
            [(tagged? else-node 'none) #f]
            [(tagged? else-node 'some) (sexpr->lines (cadr else-node))]
            [else (error 'sexpr->ast "bad else-lines: ~s" else-node)]))
        (if-command branches else-lines
                    (map sexpr->redir (list-field fs 'redirs))
                    (field fs 'negated))]
       [(for-command)
        (define fs (fields cmd))
        (define words-node (field fs 'words))
        (define words
          (cond
            [(equal? words-node '(default)) 'default]
            [(tagged? words-node 'list)
             (map sexpr->word-token (cdr words-node))]
            [else (error 'sexpr->ast "bad for words: ~s" words-node)]))
        (for-command (field fs 'var)
                     words
                     (sexpr->lines (field fs 'body))
                     (map sexpr->redir (list-field fs 'redirs))
                     (field fs 'negated))]
       [(while-command)
        (define fs (fields cmd))
        (while-command (field fs 'kind)
                       (sexpr->lines (field fs 'condition))
                       (sexpr->lines (field fs 'body))
                       (map sexpr->redir (list-field fs 'redirs))
                       (field fs 'negated))]
       [(case-command)
        (define fs (fields cmd))
        (define clauses-node (list-field fs 'clauses))
        (define clauses
          (map (λ (cl)
                 (unless (tagged? cl 'clause)
                   (error 'sexpr->ast "bad case clause: ~s" cl))
                 (define cfs (fields cl))
                 (define pats-node (list-field cfs 'patterns))
                 (cons (map sexpr->word-token pats-node)
                       (sexpr->lines (field cfs 'body))))
               clauses-node))
        (case-command (sexpr->word-token (field fs 'word))
                      clauses
                      (map sexpr->redir (list-field fs 'redirs))
                      (field fs 'negated))]
       [(function-def)
        (define fs (fields cmd))
        (function-def (field fs 'name)
                      (sexpr->command (field fs 'body)))]
       [else
        (error 'sexpr->ast "unsupported serialized command tag: ~s" (car cmd))])]))

(define (sexpr->ast data)
  (cond
    [(tagged? data 'command-line) (sexpr->command-line data)]
    [(tagged? data 'pipeline) (sexpr->pipeline data)]
    [(tagged? data 'lines) (sexpr->lines data)]
    [else (sexpr->command data)]))
