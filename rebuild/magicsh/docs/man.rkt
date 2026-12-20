#lang racket

;;; rebuild/magicsh/docs/man.rkt - 调用系统 man 取 shell 命令文档
;;;
;;; 只使用外部 `man` 命令；不存在或没有对应页面时返回 #f。
;;; 结果按 name/section 缓存。输出通过 `-P cat` 取纯文本，去掉 backspace 过印。
;;; 可用 MAGICSH_MAN 指定 man 可执行文件。
;;;
;;; 默认只查 shell 命令节 section 1；由调用方决定 #:section。

(require racket/list
         racket/port
         racket/string
         racket/system
         "../env/process-env.rkt"
         "../os/linux/fd.rkt"
         "../os/linux/signal.rkt"
         "../os/linux/process.rkt"
         "../os/linux/child-manager.rkt")

(provide (struct-out man-page)
         man-page-result
         man-page-text
         man-page-lines
         man-available?
         clean-man-text
         strip-backspaces
         looks-like-missing?)

(struct man-page (content section) #:transparent)

(define (resolve-man)
  (define configured (getenv "MAGICSH_MAN"))
  (and configured
       (or (find-executable-path configured)
           (and (file-exists? configured) configured)
           #f)))

;; Termux 的 man 在 $PREFIX/bin；正常 PATH 下 find-executable-path 也能找到，
;; 这里作为 PATH 被裁剪时的兜底。
(define (termux-man)
  (define p (getenv "PREFIX"))
  (and p (find-executable-path (build-path p "bin" "man"))))

(define (man-exe)
  (or (resolve-man)
      (find-executable-path "man")
      (termux-man)
      (find-executable-path "/usr/bin/man")
      (find-executable-path "/bin/man")
      (find-executable-path "/usr/local/bin/man")))

(define (man-available?) (and (man-exe) #t))

(define (strip-backspaces s)
  (let loop ([cs (string->list s)] [acc '()])
    (cond
      [(null? cs) (list->string (reverse acc))]
      [(char=? (car cs) #\backspace)
       (loop (cdr cs) (if (pair? acc) (cdr acc) acc))]
      [else (loop (cdr cs) (cons (car cs) acc))])))

(define (clean-man-text s)
  (define no-cr (string-replace s "\r" ""))
  (strip-backspaces no-cr))

(define (looks-like-missing? text)
  (or (regexp-match? #rx"No manual entry" text)
      (regexp-match? #rx"no manual entry" text)
      ;; 只匹配 man 的错误句式；不要用“没有.*手册页”，中文页面正文里
      ;; 可能同时出现“没有”和“手册页”，那会误杀。
      (regexp-match? #rx"没有关于.*手册页" text)
      (regexp-match? #rx"没有.*节.*手册页条目" text)))

(define (man-locale)
  ;; 例如 MAGICSH_MAN_LOCALE=zh_CN 强制中文页；不设则跟随进程 LANG/LC_ALL。
  (let ([v (getenv "MAGICSH_MAN_LOCALE")])
    (and (string? v) (not (string=? v "")) v)))

(define (man-env->envp)
  (define env (process-environment-hash))
  (append
   (for/list ([(k v) (in-hash env)])
     (format "~a=~a" k v))
   (list #f)))

;; Capture a short-lived child without Racket's subprocess/reaper machinery:
;; Racket CS's subprocess support creates a thread that unblocks SIGCHLD,
;; stealing signals from magicsh's signalfd-based shell job control.  The
;; capture is registered in the unified child manager as kind 'capture, spawns
;; with posix_spawn in its own pgroup, reads stdout/stderr through pipes, and
;; waits its own pid with waitpid(WNOHANG) without touching the tty/pgrp
;; foreground handoff.  (This runs inside the docs helper process; keeping the
;; same manager discipline makes the capture lifecycle uniform everywhere.)
(define (run-man-command args)
  (define exe (man-exe))
  (and exe
       (with-handlers ([exn:fail? (λ (_e) #f)])
         (define locale (man-locale))
         (define args*
           (if locale (append (list "-L" locale) args) args))
         (define-values (out-r out-w) (pipe-cloexec))
         (define-values (err-r err-w) (pipe-cloexec))
         (define fa (new-file-actions))
         (define mgr default-child-manager)
         (define pid #f)
         (define out-text "")
         (define err-text "")
         (define (close-all!)
           (for ([fd (in-list (list out-r out-w err-r err-w))])
             (when (and fd (>= fd 0)) (close-fd fd)))
           (destroy-file-actions! fa))
         (dynamic-wind
           void
           (λ ()
             (file-actions-addopen! fa 0 "/dev/null" O_RDONLY 0)
             (file-actions-adddup2! fa out-w 1)
             (file-actions-adddup2! fa err-w 2)
             (set! pid
                   (child-manager-spawn! mgr
                                         exe
                                         (append (list exe) args* (list #f))
                                         (man-env->envp)
                                         fa
                                         0
                                         #:kind 'capture
                                         #:meta 'man))
             (destroy-file-actions! fa)
             (close-fd out-w) (set! out-w #f)
             (close-fd err-w) (set! err-w #f)
             (define out-port (fd->port out-r '(read)))
             (define err-port (fd->port err-r '(read)))
             (define out-pump
               (thread
                (λ ()
                  (with-handlers ([exn? void])
                    (set! out-text (port->string out-port)))
                  (with-handlers ([exn? void]) (close-input-port out-port)))))
             (define err-pump
               (thread
                (λ ()
                  (with-handlers ([exn? void])
                    (set! err-text (port->string err-port)))
                  (with-handlers ([exn? void]) (close-input-port err-port)))))
             (define start (current-inexact-milliseconds))
             (define deadline (+ start 15000))
             (let wait-loop ([term-sent? #f] [kill-sent? #f])
               (define-values (kind val) (child-manager-wait-pid! mgr pid WNOHANG))
               (cond
                 [(memq kind '(exited signaled))
                  (thread-wait out-pump)
                  (thread-wait err-pump)
                  (define status
                    (if (eq? kind 'exited) val (+ 128 val)))
                  (and (zero? status)
                       (let ([text out-text])
                         (and (non-empty-string? (string-trim text))
                              (not (looks-like-missing? text))
                              text)))]
                 [else
                  (define now (current-inexact-milliseconds))
                  (define term-sent?*
                    (if (and (not term-sent?) (> now deadline))
                        (begin (child-manager-send-signal! mgr pid SIGTERM) #t)
                        term-sent?))
                  (define kill-sent?*
                    (if (and term-sent?* (not kill-sent?) (> now (+ deadline 300)))
                        (begin (child-manager-send-signal! mgr pid SIGKILL) #t)
                        kill-sent?))
                  (sleep 0.005)
                  (wait-loop term-sent?* kill-sent?*)])))
           (λ ()
             ;; Normal exit already removed the record; on exception/timeout
             ;; force-terminate and reap through the same manager path.
             (when (and pid (> pid 0) (child-manager-ref mgr pid))
               (with-handlers
                   ([exn? void])
                 (child-manager-terminate! mgr pid
                                           #:grace-ms 20
                                           #:timeout-ms 500)))
             (close-all!))))))

;; 先试 man-db 的 -P cat，再试 GNU --pager=cat，兼容少数实现。
(define (run-man section name)
  (define sec (format "~a" section))
  (define text
    (or (run-man-command (list "-P" "cat" sec name))
        (run-man-command (list "--pager=cat" sec name))))
  text)

(define (drop-trailing-blank-lines lines)
  (reverse
   (let loop ([ls (reverse lines)])
     (cond
       [(null? ls) '()]
       [(string=? (string-trim (car ls)) "") (loop (cdr ls))]
       [else ls]))))

(define (man-sections-for section)
  (list (format "~a" (or section 1))))

(define (make-man-page text section)
  (man-page
   (let* ([clean (clean-man-text text)]
          [lines (string-split clean "\n" #:trim? #f)]
          [lines* (drop-trailing-blank-lines lines)])
     (string-join lines* "\n"))
   section))

;; → man-page | #f
;; 不做模块级缓存：需要缓存的 helper 用 #:cache 显式持有结果。
;; 只缓存命中（不缓存缺失，方便安装 man 页后立即生效）。
(define (man-page-result name #:section [section 1] #:cache [cache #f])
  (cond
    [(not (string? name)) #f]
    [else
     (define key (list 'man-page name section (man-locale)))
     (cond
       [(and cache (hash-has-key? cache key)) (hash-ref cache key)]
       [else
        (define sections (man-sections-for section))
        (define found
          (for/or ([s (in-list sections)])
            (define text (run-man s name))
            (and text (make-man-page text s))))
        (when (and cache found) (hash-set! cache key found))
        found])]))


(define (man-page-text name #:section [section 1])
  (define page (man-page-result name #:section section))
  (and page (man-page-content page)))

(define (man-page-lines name #:section [section 1])
  (define text (man-page-text name #:section section))
  (and text (string-split text "\n" #:trim? #f)))
