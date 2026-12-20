#lang racket

;;; rebuild/magicsh/docs/racket-docs.rkt - Racket identifier -> docs
;;;
;;; DrRacket-style lookup:
;;;   setup/xref          module + symbol -> definition tag
;;;   scribble/blueboxes  bluebox signature/contract strings
;;;   doc-html.rkt        fallback: extract body from local HTML docs
;;;
;;; The caller supplies candidate modules (racket/base, racket, session
;;; requires, ...).  Caches are explicit and owned by the docs helper process.

(require racket/list
         racket/string
         (only-in setup/xref load-collections-xref)
         (only-in setup/dirs get-doc-search-dirs)
         (only-in scribble/xref xref-binding->definition-tag xref-tag->path+anchor)
         (only-in scribble/blueboxes make-blueboxes-cache fetch-blueboxes-strs)
         "doc-html.rkt")

(provide
 (struct-out racket-doc)
 docs-for
 racket-doc->lines
 racket-doc->text
 racket-doc-diagnostic-lines)

(struct racket-doc (name signature body) #:transparent)

(define (cache-get cache key make)
  (if (not cache)
      (make)
      (if (hash-has-key? cache key)
          (hash-ref cache key)
          (let ([v (make)]) (hash-set! cache key v) v))))

(define (tag-for id mods xref)
  (for/or ([m (in-list mods)])
    (with-handlers ([exn:fail? (λ (_) #f)])
      (xref-binding->definition-tag xref (list m id) #f))))

;; id : string, mods : listof module path.  -> doc | #f
(define (docs-for id #:modules [mods '()] #:cache [cache #f])
  (define xref (cache-get cache 'xref (lambda () (load-collections-xref))))
  (define id* (string->symbol id))
  (define tag (tag-for id* mods xref))
  (and tag
       (cache-get cache (cons 'doc tag)
                  (lambda ()
                    (define sig (tag->bluebox tag xref cache))
                    (define body (tag->html-body tag (not sig) cache))
                    (racket-doc id sig body)))))

(define (fetch-strs tag cache)
  (with-handlers ([exn:fail? (λ (_) #f)])
    (fetch-blueboxes-strs tag #:blueboxes-cache cache)))

(define (tag-dir tag xref)
  (define path
    (with-handlers ([exn:fail? (λ (_) #f)])
      (define-values (p _a) (xref-tag->path+anchor xref tag))
      p))
  (and (path? path)
       (let-values ([(d _f _m) (split-path path)]) d)))

(define (tag->bluebox tag xref cache)
  (define root-cache
    (cache-get cache 'bluebox-root-cache (lambda () (make-blueboxes-cache #t))))
  (define bbs
    (or (fetch-strs tag root-cache)
        (let* ([dir (tag-dir tag xref)])
          (and dir
               (file-exists? (build-path dir "blueboxes.rktd"))
               (let ([dcache (cache-get cache (cons 'bluebox-dir dir)
                                        (lambda ()
                                          (make-blueboxes-cache
                                           #t #:blueboxes-dirs (list dir))))])
                 (fetch-strs tag dcache))))))
  (and (pair? bbs) (string-join bbs "\n")))

(define (tag->html-body tag include-signature? cache)
  (define uri
    (with-handlers ([exn:fail? (λ (_) #f)])
      (docs-uri-for-tag tag #:cache cache)))
  (define body
    (and uri
         (with-handlers ([exn:fail? (λ (_) #f)])
           (extract-documentation-for-selected-element
            uri #:include-signature? include-signature? #:cache cache))))
  (and (string? body) (non-empty-string? body) body))

(define (racket-doc->text d)
  (define sig (racket-doc-signature d))
  (define body (racket-doc-body d))
  (string-append
   (cond [sig sig]
         [body ""]
         [else (racket-doc-name d)])
   (if body (string-append (if sig "\n\n" "") body) "")
   "\n"))

;; Format a doc as docs window lines with section headers.
(define (racket-doc->lines d)
  (define name (racket-doc-name d))
  (define sig (racket-doc-signature d))
  (define body (racket-doc-body d))
  (append
   (list (format "~a" name))
   (if (and sig (non-empty-string? (string-trim sig)))
       (cons "── 签名 / 契约 ──"
             (string-split (string-trim sig) "\n" #:trim? #f))
       '())
   (if (and body (non-empty-string? (string-trim body)))
       (cons "── 文档 ──"
             (string-split (string-trim body) "\n" #:trim? #f))
       '())))

;; Diagnostics shown when an identifier has no library docs.
(define (termux?)
  (define p (getenv "PREFIX"))
  (and p (string-contains? p "com.termux")))

(define (racket-doc-diagnostic-lines)
  (define dirs
    (with-handlers ([exn:fail? (λ (_) '())])
      (get-doc-search-dirs)))
  (define (has-blueboxes? d)
    (with-handlers ([exn:fail? (λ (_) #f)])
      (file-exists? (build-path d "blueboxes.rktd"))))
  (append
   (list "Racket 文档目录：")
   (if (null? dirs)
       (list "  （空）")
       (for/list ([d (in-list dirs)])
         (format "  ~a ~a" d (if (directory-exists? d) "存在" "缺失"))))
   (list (format "blueboxes.rktd：~a"
                 (if (for/or ([d (in-list dirs)]) (has-blueboxes? d))
                     "存在"
                     "缺失")))
   (if (termux?)
       (list "Termux：确认 Racket 包包含文档；C 文档需要 man + man-pages。")
       '())
   (list "若文档目录存在但索引缺失：raco setup --doc-index --pkgs <pkg>")))
