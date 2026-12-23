#lang racket

;;; rebuild/magicsh/completion/shell.rkt
;;;
;;; Shell completion providers composed from the core algebra:
;;;   command names = bindings + aliases + reserved keywords + PATH executables
;;;   variables     = config vars + inherited env + runtime-derived + specials
;;;   files/dirs    = cwd/PATH-aware filesystem entries with shell quoting
;;;
;;; All providers read an explicit session snapshot from the request source;
;;; no global state is consulted.

(require racket/file
         racket/list
         racket/path
         racket/set
         racket/string
         "../env/config.rkt"
         "../env/runtime.rkt"
         "../env/effective.rkt"
         "../env/command-spec.rkt"
         "../exec/lookup.rkt"
         "../posix/alias.rkt"
         "../session.rkt"
         "core.rkt"
         "context.rkt")

(provide
 shell-completion-provider
 shell-command-provider
 shell-variable-provider
 shell-file-provider
 shell-quote-word
 path-command-names)

;; ── helpers ───────────────────────────────────────────────────────────

(define (request-session req)
  (completion-request-source req))

(define (request-config req)
  (session-config-env (request-session req)))

(define (request-runtime req)
  (session-runtime-env (request-session req)))

(define shell-keywords
  '("if" "then" "elif" "else" "fi" "for" "in" "do" "done"
    "while" "until" "case" "esac" "function"))

(define (string-prefix? s prefix)
  (and (>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (safe-string<? a b)
  (string<? a b))

(define (executable-file? p)
  (and (file-exists? p)
       (not (directory-exists? p))
       (with-handlers ([exn? (λ (_) #f)])
         (and (member 'execute (file-or-directory-permissions p)) #t))))

(define (path-command-names cfg rt)
  (define env (effective-process-env cfg rt))
  (define path (or (hash-ref env "PATH" #f) ""))
  (define names
    (append*
     (for/list ([dir (in-list (string-split path ":" #:trim? #f))]
                #:when (not (string=? dir "")))
       (with-handlers
           ([exn? (λ (_) '())])
         (for/list ([entry (in-list (directory-list dir))]
                    #:when
                    (let ([name (path->string entry)])
                      (and (not (string=? name ""))
                           (not (char=? (string-ref name 0) #\.))
                           (executable-file? (build-path dir entry)))))
           (path->string entry))))))
  (sort (remove-duplicates names equal?) safe-string<?))

(define (binding-command-kind cfg name)
  (define-values (kind detail) (classify-command cfg name))
  (define priority
    (case kind
      [(missing-command missing-def) 2]
      [(external) 1]
      [else 0]))
  (define k
    (case kind
      [(external) 'external]
      [(in-process)
       (if (command-spec? detail)
           (case (command-spec-kind detail)
             [(builtin) 'builtin]
             [(shell-function) 'function]
             [(alias) 'alias]
             [else 'command])
           'command)]
      [else 'command]))
  (values k priority))

;; ── command providers ─────────────────────────────────────────────────

(define (bindings-provider)
  (λ (req)
    (define cfg (request-config req))
    (for/list ([name (in-list (config-env-binding-keys cfg))])
      (define-values (kind priority) (binding-command-kind cfg name))
      (candidate name #:kind kind #:priority priority))))

(define (alias-provider)
  (λ (req)
    (define rt (request-runtime req))
    (for/list ([name (in-list (sort (hash-keys (runtime-env-aliases rt))
                                    safe-string<?))])
      (candidate name #:kind 'alias #:priority 1))))

(define (keyword-provider)
  (λ (_req)
    (for/list ([kw (in-list shell-keywords)])
      (candidate kw #:kind 'keyword #:priority 2))))

(define (path-command-provider)
  (λ (req)
    (define cfg (request-config req))
    (define rt (request-runtime req))
    (for/list ([name (in-list (path-command-names cfg rt))])
      (candidate name #:kind 'external #:priority 3))))

(define shell-command-provider
  (merge-provider
   (bindings-provider)
   (alias-provider)
   (keyword-provider)
   (path-command-provider)))

;; ── variable provider ─────────────────────────────────────────────────

(define special-variable-names
  '("?" "#" "@" "*" "$" "!" "-" "0"))

(define (variable-names cfg rt)
  (define cfg-names (config-env-var-keys cfg))
  (define env-names (hash-keys (runtime-env-inherited-env rt)))
  (define derived '("PWD" "OLDPWD" "work-path"))
  (sort (remove-duplicates
         (append cfg-names env-names derived special-variable-names)
         equal?)
        safe-string<?))

(define shell-variable-provider
  (λ (req)
    (define prefix (completion-request-prefix req))
    (define brace? (string-prefix? prefix "${"))
    (define lead (if brace? "${" "$"))
    (define name-prefix
      (cond
        [(and brace? (>= (string-length prefix) 2))
         (substring prefix 2)]
        [(and (>= (string-length prefix) 1)
              (char=? (string-ref prefix 0) #\$))
         (substring prefix 1)]
        [else prefix]))
    (define cfg (request-config req))
    (define rt (request-runtime req))
    (for/list ([name (in-list (variable-names cfg rt))]
               #:when (string-prefix? name name-prefix))
      (define text (if brace?
                       (string-append "${" name "}")
                       (string-append "$" name)))
      (candidate text #:kind 'variable #:priority 0))))

;; ── file/dir provider ─────────────────────────────────────────────────

(define (shell-quote-word s)
  (cond
    [(string=? s "") "''"]
    [(regexp-match? #px"^[A-Za-z0-9_./:=+,@%-]+$" s) s]
    [else (string-append "'" (string-replace s "'" "'\\''") "'")]))

(define (last-slash-index s)
  (let loop ([i (sub1 (string-length s))])
    (cond
      [(< i 0) #f]
      [(char=? (string-ref s i) #\/) i]
      [else (loop (sub1 i))])))

(define (expand-tilde-dir dir cfg rt)
  (cond
    [(string-prefix? dir "~/")
     (define home (or (shell-var-value cfg rt "HOME") ""))
     (string-append home "/" (substring dir 2))]
    [else dir]))

(define (shell-file-provider)
  (λ (req)
    (define prefix (completion-request-prefix req))
    (define cfg (request-config req))
    (define rt (request-runtime req))
    (define cwd (runtime-env-cwd rt))
    (define slash (last-slash-index prefix))
    (define-values (dir-display base dir-path)
      (cond
        [slash
         (define dd (substring prefix 0 (add1 slash)))
         (define b (substring prefix (add1 slash)))
         (define expanded (expand-tilde-dir dd cfg rt))
         (values dd b (if (absolute-path? expanded)
                          expanded
                          (build-path cwd expanded)))]
        [else
         (values "" prefix cwd)]))
    (define entries
      (with-handlers ([exn? (λ (_) '())])
        (directory-list dir-path)))
    (define include-hidden? (string-prefix? base "."))
    (for/fold ([acc '()]) ([entry (in-list entries)])
      (define name (path->string entry))
      (define full (build-path dir-path entry))
      (if (and (not (string=? name ""))
               (or include-hidden?
                   (not (char=? (string-ref name 0) #\.)))
               (string-prefix? name base)
               (or (directory-exists? full)
                   (file-exists? full)))
          (let* ([dir? (directory-exists? full)]
                 [raw (string-append dir-display name (if dir? "/" ""))])
            (cons (candidate raw
                             #:insert (shell-quote-word raw)
                             #:kind (if dir? 'dir 'file)
                             #:priority 0)
                  acc))
          acc))))

;; ── dispatch by context ───────────────────────────────────────────────

(define shell-completion-provider
  (dispatch-provider
   (λ (req) (completion-context-kind (completion-request-context req)))
   `((command . ,shell-command-provider)
     (variable . ,shell-variable-provider)
     (redirect-target . ,(shell-file-provider))
     (assignment-value . ,(shell-file-provider))
     (argument . ,(shell-file-provider)))
   #:else (shell-file-provider)))
