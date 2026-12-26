#lang racket

;;; magicsh/syntax/shell-lexicon.rkt - shared shell lexical facts (pure data)
;;;
;;; One source of truth for shell vocabulary shared by the parser, the input
;;; highlighter, completion context extraction, docs target extraction and the
;;; default command registry:
;;;   * word delimiter sets for tolerant UI scanners (completion/docs)
;;;   * shell grammar reserved words
;;;   * keyword roles used by editor/shell-scan.rkt
;;;   * default builtin command names used by env/default.rkt
;;;
;;; This module intentionally has no dependencies so any layer (syntax, env,
;;; editor, completion, docs) can require it without creating cycles.

(provide
 shell-word-delimiters
 shell-completion-delimiters
 repl-word-delimiters
 shell-operator-chars
 shell-reserved-words
 shell-control-keywords
 shell-def-keywords
 shell-builtin-names)

;; Delimiters that end the current shell word for tolerant cursor scanners.
;; This is the base set without '='; completion adds '=' because assignment
;; values are completed after NAME=.
(define shell-word-delimiters
  (list #\space #\tab #\newline #\return
        #\; #\| #\& #\< #\> #\( #\) #\{ #\}
        #\[ #\] #\' #\" #\`))

(define shell-completion-delimiters
  (cons #\= shell-word-delimiters))

(define repl-word-delimiters
  (list #\space #\tab #\newline #\return
        #\( #\) #\[ #\] #\{ #\}
        #\' #\" #\` #\, #\;))

;; Characters that split shell command segments for docs target lookup.
(define shell-operator-chars
  (list #\; #\| #\& #\< #\> #\( #\) #\{ #\}
        #\newline #\return))

;; Grammar-reserved words (also the completion keyword candidate set).
(define shell-reserved-words
  '("if" "then" "elif" "else" "fi" "for" "in" "do" "done"
    "while" "until" "case" "esac" "function"))

;; Scanner keyword categories.  Order matters in shell-keyword-role:
;; control > definition > builtin.
(define shell-control-keywords
  '("if" "then" "elif" "else" "fi"
    "for" "in" "do" "done"
    "while" "until" "case" "esac" "select"
    "break" "continue" "return"))

(define shell-def-keywords
  '("function" "source" "." "eval" "export" "unset" "set" "shift"
    "local" "readonly" "declare" "typeset" "command" "builtin"
    "exit" "trap" "alias" "unalias"))

;; Default builtin command names.  env/default.rkt builds its builtin
;; definitions from this list and editor/shell-scan.rkt highlights them, so
;; the two cannot drift.
(define shell-builtin-names
  '("echo" "pwd" "cd" "export" "unset" "true" "false" ":" "test" "["
    "source" "." "eval" "set" "shift" "break" "continue" "return"
    "exit" "exec" "command" "read" "getopts" "umask" "readonly"
    "times" "hash" "printf" "trap" "alias" "unalias" "type"
    "help" "jobs" "fg" "bg" "wait" "kill"))
