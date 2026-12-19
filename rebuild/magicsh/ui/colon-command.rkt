#lang racket

;;; rebuild/magicsh/ui/colon-command.rkt
;;;
;;; Shared colon-command vocabulary for interactive display tools (env/diff
;;; panel, help, theme/mode hot switch, snapshot import/export).

(require racket/list
         racket/string)

(provide
 (struct-out colon-command-doc)
 colon-command-docs
 colon-command?
 parse-colon-command
 colon-command-help-line)

(struct colon-command-doc (name description usage) #:transparent)

(define colon-command-docs
  (list
   (colon-command-doc "env" "show config-env diff panel" ":env")
   (colon-command-doc "diff" "show config-env diff panel" ":diff")
   (colon-command-doc "help" "open help/keymap panel" ":help")
   (colon-command-doc "close" "close display panels" ":close")
   (colon-command-doc "clear" "clear notices" ":clear")
   (colon-command-doc "mode" "switch input mode (shell|sexp)" ":mode shell|sexp")
   (colon-command-doc "theme" "switch theme preset" ":theme default|bright|mono|solarized")
   (colon-command-doc "snapshot-save" "save config snapshot to file" ":snapshot-save FILE")
   (colon-command-doc "snapshot-load" "load config snapshot from file" ":snapshot-load FILE")))

(define (colon-command? input)
  (and (string? input)
       (let ([s (string-trim input)])
         (and (positive? (string-length s))
              (char=? (string-ref s 0) #\:)))))

(define (parse-colon-command input)
  (define s (string-trim input))
  (unless (and (positive? (string-length s))
               (char=? (string-ref s 0) #\:))
    (error 'parse-colon-command "not a colon command: ~a" input))
  (define parts (string-split (substring s 1) #px"\\s+" #:trim? #f))
  (define nonempty (filter (λ (p) (positive? (string-length p))) parts))
  (cond
    [(null? nonempty) (values "" '())]
    [else (values (car nonempty) (cdr nonempty))]))

(define (colon-command-help-line doc)
  (format "~a  ~a" (colon-command-doc-usage doc)
          (colon-command-doc-description doc)))
