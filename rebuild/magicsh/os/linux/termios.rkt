#lang racket

;;; rebuild/magicsh/os/linux/termios.rkt - minimal Linux termios FFI
;;;
;;; Responsibility: snapshot and restore only the terminal fields magicsh
;;; changes (lflag, iflag, oflag, VMIN, VTIME), and derive the raw-mode state
;;; used by the editor from the outer cooked state.  The 60-byte Linux termios
;;; layout matches the assumptions used by racket-tui's terminal layer.

(require ffi/unsafe
         "ffi.rkt")

(provide
 (struct-out termios-state)
 ICANON ECHO ISIG IEXTEN
 IXON ICRNL INLCR IGNCR
 OPOST OCRNL ONLCR
 VMIN VTIME TCSAFLUSH
 read-termios-state apply-termios-state!
 make-raw-state
 termios-canonical? termios-echo? termios-opost?)

(define tcgetattr (libc-fn 'tcgetattr (_fun _int _pointer -> _int)))
(define tcsetattr (libc-fn 'tcsetattr (_fun _int _int _pointer -> _int)))

(define TCSAFLUSH 2)
(define ICANON 2)
(define ECHO 8)
(define ISIG 1)
(define IEXTEN 32768)
(define IXON 1024)
(define ICRNL 256)
(define INLCR 64)
(define IGNCR 128)
(define OPOST 1)
(define OCRNL 8)
(define ONLCR 4)
(define VMIN 6)
(define VTIME 5)

(define TERMIOS-SIZE 60)
(define IFLAG-OFFSET 0)
(define OFLAG-OFFSET 4)
(define LFLAG-OFFSET 12)
(define CC-OFFSET 17)

(struct termios-state (lflag iflag oflag vmin vtime) #:transparent)

(define (flag-ref t off)
  (for/fold ([v 0]) ([i (in-range 3 -1 -1)])
    (+ (arithmetic-shift v 8) (bytes-ref t (+ off i)))))

(define (flag-set! t off v)
  (for ([i 4])
    (bytes-set! t (+ off i) (bitwise-and v #xff))
    (set! v (arithmetic-shift v -8)))
  t)

(define (make-termios) (make-bytes TERMIOS-SIZE 0))

(define (read-termios-state [fd 0])
  (define t (make-termios))
  (unless (zero? (tcgetattr fd t))
    (error 'read-termios-state "tcgetattr failed"))
  (termios-state
   (flag-ref t LFLAG-OFFSET)
   (flag-ref t IFLAG-OFFSET)
   (flag-ref t OFLAG-OFFSET)
   (bytes-ref t (+ CC-OFFSET VMIN))
   (bytes-ref t (+ CC-OFFSET VTIME))))

(define (apply-termios-state! st [fd 0])
  (define t (make-termios))
  (unless (zero? (tcgetattr fd t))
    (error 'apply-termios-state! "tcgetattr failed"))
  (flag-set! t LFLAG-OFFSET (termios-state-lflag st))
  (flag-set! t IFLAG-OFFSET (termios-state-iflag st))
  (flag-set! t OFLAG-OFFSET (termios-state-oflag st))
  (bytes-set! t (+ CC-OFFSET VMIN) (termios-state-vmin st))
  (bytes-set! t (+ CC-OFFSET VTIME) (termios-state-vtime st))
  (unless (zero? (tcsetattr fd TCSAFLUSH t))
    (error 'apply-termios-state! "tcsetattr failed"))
  (void))

(define (make-raw-state st)
  (define (clear bits v) (bitwise-and v (bitwise-not bits)))
  (termios-state
   (clear (bitwise-ior ICANON ECHO ISIG IEXTEN) (termios-state-lflag st))
   (clear (bitwise-ior IXON ICRNL INLCR IGNCR) (termios-state-iflag st))
   (clear (bitwise-ior OPOST OCRNL ONLCR) (termios-state-oflag st))
   0
   0))

(define (termios-canonical? st)
  (not (zero? (bitwise-and (termios-state-lflag st) ICANON))))
(define (termios-echo? st)
  (not (zero? (bitwise-and (termios-state-lflag st) ECHO))))
(define (termios-opost? st)
  (not (zero? (bitwise-and (termios-state-oflag st) OPOST))))
