#lang racket

;;; rebuild/magicsh/ast/io.rkt
;;;
;;; Serialization of parsed shell ASTs to/from plain s-expressions.  Used by
;;; config snapshots to store shell-function bodies without storing closures.

(require "model.rkt")

(provide ast->sexpr sexpr->ast current-ir-version)

(define current-ir-version 3)

;; ── encode ────────────────────────────────────────────────────────────

(define (piece->sexpr p)
  (cond
    [(lit? p) `(lit ,(lit-text p) ,(lit-quoted? p))]
    [(var? p) `(var ,(var-name p) ,(var-split? p))]
    [(cmdsub? p)
     `(cmdsub
       (source ,(cmdsub-source p))
       (program ,(if (cmdsub-program p)
                     (lines->sexpr (cmdsub-program p))
                     '(none)))
       (split ,(cmdsub-split? p)))]
    [(param? p)
     `(param
       (name ,(param-name p))
       (op ,(param-op p))
       (operand ,(cond
                   [(not (param-operand p)) '(none)]
                   [(word-token? (param-operand p))
                    `(word ,(word-token->sexpr (param-operand p)))]
                   [else `(raw ,(param-operand p))]))
       (split ,(param-split? p)))]
    [(arith-exp? p) `(arith-exp ,(arith-exp-source p) ,(arith-exp-split? p))]
    [else (error 'ast->sexpr "unknown word piece: ~s" p)]))

(define (word-token->sexpr wt)
  `(word-token ,@(map piece->sexpr (word-token-pieces wt))))

(define (redir->sexpr r)
  (define target (redir-target r))
  `(redir ,(redir-kind r) ,(redir-fd r)
          ,(cond
             [(word-token? target)
              `(target-word ,(word-token->sexpr target))]
             [(heredoc-body? target)
              `(target-heredoc ,(word-token->sexpr (heredoc-body-parts target))
                               ,(heredoc-body-expand? target)
                               ,(heredoc-body-strip? target))]
             [else `(target-value ,target)])))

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
    [(direct-command? cmd)
     (when (procedure? (direct-command-handler cmd))
       (error 'ast->sexpr "cannot serialize direct-command with procedure handler"))
     `(direct-command
       (name ,(direct-command-name cmd))
       (args ,@(direct-command-args cmd))
       (program ,(direct-command-program cmd))
       (handler ,(direct-command-handler cmd))
       (redirs ,@(map redir->sexpr (direct-command-redirs cmd))))]
    [(arith-command? cmd)
     `(arith-command
       (source ,(arith-command-source cmd))
       (redirs ,@(map redir->sexpr (arith-command-redirs cmd)))
       (negated ,(arith-command-negated? cmd)))]
    [(arith-for-command? cmd)
     `(arith-for-command
       (init ,(arith-for-command-init cmd))
       (cond ,(arith-for-command-cond cmd))
       (update ,(arith-for-command-update cmd))
       (body ,(lines->sexpr (arith-for-command-body cmd)))
       (redirs ,@(map redir->sexpr (arith-for-command-redirs cmd)))
       (negated ,(arith-for-command-negated? cmd)))]
    [else
     (error 'ast->sexpr "unsupported AST node for serialization: ~s" cmd)]))

(define (ast->node-sexpr ast)
  (cond
    [(command-line? ast) (command-line->sexpr ast)]
    [(pipeline? ast) (pipeline->sexpr ast)]
    [(and (list? ast) (andmap command-line? ast))
     (lines->sexpr ast)]
    [else (command->sexpr ast)]))

(define (ast->sexpr ast)
  `(ir
    (version ,current-ir-version)
    (node ,(ast->node-sexpr ast))))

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
    [(tagged? p 'cmdsub)
     (cond
       [(= (length p) 3)
        ;; legacy (cmdsub "source" split)
        (cmdsub (cadr p) #f (caddr p))]
       [else
        (define fs (fields p))
        (define prog-node (field fs 'program))
        (define prog
          (cond
            [(equal? prog-node '(none)) #f]
            [(tagged? prog-node 'lines) (sexpr->lines prog-node)]
            [else (error 'sexpr->ast "bad cmdsub program: ~s" prog-node)]))
        (cmdsub (field fs 'source) prog (field fs 'split))])]
    [(tagged? p 'param)
     (define fs (fields p))
     (define operand-node (field fs 'operand))
     (define operand
       (cond
         [(equal? operand-node '(none)) #f]
         [(tagged? operand-node 'word) (sexpr->word-token (cadr operand-node))]
         [(tagged? operand-node 'raw) (cadr operand-node)]
         [else (error 'sexpr->ast "bad param operand: ~s" operand-node)]))
     (param (field fs 'name)
            (field fs 'op)
            operand
            (field fs 'split))]
    [(tagged? p 'arith-exp) (arith-exp (cadr p) (caddr p))]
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
      [(tagged? target-node 'target-heredoc)
       (heredoc-body (sexpr->word-token (cadr target-node))
                     (caddr target-node)
                     (cadddr target-node))]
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
       [(direct-command)
        (define fs (fields cmd))
        (define handler (field fs 'handler))
        (when (procedure? handler)
          (error 'sexpr->ast "cannot deserialize procedure direct-command handler"))
        (direct-command (field fs 'name)
                        (list-field fs 'args)
                        handler
                        (field fs 'program)
                        (map sexpr->redir (list-field fs 'redirs)))]
       [(arith-command)
        (define fs (fields cmd))
        (arith-command (field fs 'source)
                       (field fs 'negated)
                       (map sexpr->redir (list-field fs 'redirs)))]
       [(arith-for-command)
        (define fs (fields cmd))
        (arith-for-command (field fs 'init)
                           (field fs 'cond)
                           (field fs 'update)
                           (sexpr->lines (field fs 'body))
                           (map sexpr->redir (list-field fs 'redirs))
                           (field fs 'negated))]
       [else
        (error 'sexpr->ast "unsupported serialized command tag: ~s" (car cmd))])]))

(define (sexpr->ast-node data)
  (cond
    [(tagged? data 'command-line) (sexpr->command-line data)]
    [(tagged? data 'pipeline) (sexpr->pipeline data)]
    [(tagged? data 'lines) (sexpr->lines data)]
    [else (sexpr->command data)]))

(define (sexpr->ast data)
  (cond
    [(tagged? data 'ir)
     (define fs (fields data))
     (define version (field fs 'version))
     (unless (and (exact-integer? version) (<= 1 version current-ir-version))
       (error 'sexpr->ast "unsupported IR version: ~s" version))
     (sexpr->ast-node (field fs 'node))]
    [else (sexpr->ast-node data)]))
