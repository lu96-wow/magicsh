#lang racket

;;; rebuild/magicsh/docs/service.rkt - docs lookup executed inside the helper process
;;;
;;; Input is a plain hash crossing the helper boundary:
;;;   id, service ('man | 'racket), name, query-name, target-kind, source, modules
;;; Output is a docs-result value (plain list at the boundary via protocol.rkt).
;;;
;;; Cache is a mutable hash owned by the helper process (never config-env/session state).

(require racket/list
         racket/string
         "model.rkt"
         "man.rkt"
         "racket-docs.rkt")

(provide docs-lookup)

(define (man-lines name page)
  (append
   (list name "── man 1 ──")
   (string-split (man-page-content page) "\n" #:trim? #f)))

(define (man-missing-lines name query-name)
  (list name
        "── man 1 ──"
        (format "没有找到 ~a 的 man(1) 手册页。" query-name)
        "确认已安装 man 和对应手册页（man-db / man-pages）。"
        "可用 MAGICSH_MAN 指定 man 可执行文件。"))

(define (racket-missing-lines name)
  (append
   (list name
         "── 文档 ──"
         "没有找到这个标识符的库文档。")
   (racket-doc-diagnostic-lines)))

(define (docs-lookup req cache)
  (define id (hash-ref req 'id))
  (define service (hash-ref req 'service))
  (define name (hash-ref req 'name))
  (define query-name (hash-ref req 'query-name name))
  (define target-kind (hash-ref req 'target-kind))
  (define source (hash-ref req 'source))
  (define modules (hash-ref req 'modules '()))
  (with-handlers
      ([exn? (λ (e)
               (docs-result id 'error name target-kind source
                            (list name "── 文档 ──"
                                  (format "文档查询失败：~a" (exn-message e)))
                            (hash 'service service)))])
    (case service
      [(man)
       (define page (man-page-result query-name #:section 1 #:cache cache))
       (if page
           (docs-result id 'ok name target-kind source
                        (man-lines name page)
                        (hash 'service 'man 'section 1))
           (docs-result id 'missing name target-kind source
                        (man-missing-lines name query-name)
                        (hash 'service 'man 'section 1)))]
      [(racket)
       (define d (docs-for query-name #:modules modules #:cache cache))
       (if d
           (docs-result id 'ok name target-kind source
                        (racket-doc->lines d)
                        (hash 'service 'racket 'modules modules))
           (docs-result id 'missing name target-kind source
                        (racket-missing-lines name)
                        (hash 'service 'racket 'modules modules)))]
      [else
       (docs-result id 'error name target-kind source
                    (list name "── 文档 ──"
                          (format "未知文档服务：~a" service))
                    (hash 'service service))])))
