#lang racket

;;; rebuild/magicsh/ui/display-effect.rkt
;;;
;;; Pure display effects interpreted by the host/TUI adapter.

(provide
 (struct-out write-ops-effect)
 (struct-out flush-effect)
 (struct-out query-cursor-effect)
 (struct-out run-command-effect)
 (struct-out run-sexp-effect)
 (struct-out exit-effect)
 (struct-out notice-effect)
 (struct-out save-config-snapshot-effect)
 (struct-out load-config-snapshot-effect)
 (struct-out set-display-profile-effect))

(struct write-ops-effect (ops) #:transparent)
(struct flush-effect () #:transparent)
(struct query-cursor-effect () #:transparent)
(struct run-command-effect (source mode) #:transparent)
(struct run-sexp-effect (source) #:transparent)
(struct exit-effect (code) #:transparent)
(struct notice-effect (lines) #:transparent)
(struct save-config-snapshot-effect (path) #:transparent)
(struct load-config-snapshot-effect (path) #:transparent)
(struct set-display-profile-effect (profile) #:transparent)
