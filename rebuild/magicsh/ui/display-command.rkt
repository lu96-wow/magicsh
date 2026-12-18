#lang racket

;;; rebuild/magicsh/ui/display-command.rkt
;;;
;;; Shared colon-command vocabulary for interactive display tools (env/diff
;;; panel, help, theme/mode hot switch, snapshot import/export).

(require racket/list
         racket/string)

(provide
 (struct-out display-command-doc)
 display-command-docs
 colon-command?
 parse-colon-command
 display-command-help-line)

(struct display-command-doc (name description usage) #:transparent)

(define display-command-docs
  (list
   (display-command-doc "env" "show config-env diff panel" ":env")
   (display-command-doc "diff" "show config-env diff panel" ":diff")
   (display-command-doc "help" "open help/keymap panel" ":help")
   (display-command-doc "close" "close display panels" ":close")
   (display-command-doc "clear" "clear notices" ":clear")
   (display-command-doc "mode" "switch input mode (shell|sexp)" ":mode shell|sexp")
   (display-command-doc "theme" "switch theme preset" ":theme default|bright|mono|solarized")
   (display-command-doc "snapshot-save" "save config snapshot to file" ":snapshot-save FILE")
   (display-command-doc "snapshot-load" "load config snapshot from file" ":snapshot-load FILE")))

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

(define (display-command-help-line doc)
  (format "~a  ~a" (display-command-doc-usage doc)
          (display-command-doc-description doc)))
