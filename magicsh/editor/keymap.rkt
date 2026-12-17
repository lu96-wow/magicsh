#lang racket

;;; magicsh - declarative editor key bindings and keymap compilation

(require racket/list
         (only-in tui
                  mods no-mods mods-ctrl? mods-alt? mods-shift?)
         "command.rkt")

(provide
 (struct-out key-binding) binding normalize-key
 make-keymap keymap? compile-keymap keymap-bind keymap-ref keymap-unbind
 keymap+)

(define (normalize-key key mods)
  (if (and (char? key)
           (mods-ctrl? mods)
           (char-alphabetic? key)
           (char-lower-case? key))
      (char-upcase key)
      key))

(define (chord-key key mods)
  (list (normalize-key key mods)
        (mods-ctrl? mods)
        (mods-alt? mods)
        (mods-shift? mods)))

(struct key-binding (key mods command) #:transparent)

(define (binding key mods command)
  (key-binding key mods command))

(struct keymap (table) #:transparent)

(define (make-keymap) (keymap (hash)))

(define (coerce-command cmd)
  (cond
    [(command? cmd) cmd]
    [(procedure? cmd) (make-command 'lambda cmd)]
    [else (error 'coerce-command "expected command or procedure: ~a" cmd)]))

(define (compile-keymap bindings)
  (for/fold ([km (make-keymap)]) ([b (in-list bindings)])
    (unless (key-binding? b)
      (error 'compile-keymap "expected key-binding, got: ~a" b))
    (keymap-bind km (key-binding-key b) (key-binding-mods b)
                 (key-binding-command b))))

(define (keymap-bind km key mods cmd)
  (keymap (hash-set (keymap-table km)
                    (chord-key key mods)
                    (coerce-command cmd))))

(define (keymap-unbind km key mods)
  (keymap (hash-remove (keymap-table km) (chord-key key mods))))

(define (keymap-ref km key mods)
  (hash-ref (keymap-table km) (chord-key key mods) #f))

(define (keymap+ . kms)
  (keymap (for/fold ([table (hash)]) ([km (in-list kms)])
            (for/fold ([t table])
                      ([(chord cmd) (in-hash (keymap-table km))])
              (hash-set t chord cmd)))))
