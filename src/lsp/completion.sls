(library (lsp completion)
  (export completion)
  (import (chezscheme) (analysis text) (analysis reader) (lsp facts) (lsp docs)
          (lsp analysis) (analysis project) (lsp protocol) (lsp state) (lsp names))

  (define-enumeration item-kind (function variable keyword module) item-kind-set)

  (define (item-kind->json k)
    (case k [(function) 3] [(variable) 6] [(keyword) 14] [else 9]))

  (define (string-prefix? prefix s)
    (and (fx<= (string-length prefix) (string-length s))
         (string=? prefix (substring s 0 (string-length prefix)))))

  ;; The report's categories include auxiliary syntax and syntax its
  ;; (expand) library binds, which are keywords as plain syntax is.
  (define (syntax-category? category)
    (let ([n (string-length category)])
      (let loop ([i 0])
        (and (fx<= (fx+ i 6) n)
             (or (string=? (substring category i (fx+ i 6)) "syntax") (loop (fx+ i 1)))))))

  ;; Scopes are approximate, and in a repaired copy a scope ends in the
  ;; closers inserted at its end, so each end is mapped alone, an end inside
  ;; inserted text to where the insertion was made.
  (define (scope-contains? m b offset)
    (or (not (binder-scope-start b))
        (let ([s (offset-map-offset m (binder-scope-start b) (edge-bias right))]
              [e (let loop ([e (binder-scope-end b)])
                   (or (offset-map-offset m e (edge-bias left))
                       (and (fx> e (binder-scope-start b)) (loop (fx- e 1)))))])
          (and s e (fx<= s offset e)))))

  (define (in-import-spec? c offset)
    (let ([forms (cst-top-level-forms c)])
      (define (import-form? x)
        (and (node? x) (eq? (node-kind x) 'list) (fx< (node-start x) offset) (fx<= offset (node-end x))
             (let ([h (node-head-token x)]) (and h (equal? (symbol-token-name c h) "import")))))
      (and (fx> (vector-length forms) 0)
           (let ([first (top-level-form-node (vector-ref forms 0))])
             (or (import-form? first)
                 (and (node? first) (exists import-form? (vector->list (node-data first)))))))))

  (define (item label kind detail start end t encoding)
    (append
      (list (cons 'label label)
            (cons 'kind (item-kind->json kind))
            (cons 'textEdit (list (cons 'range (span->json-range t encoding start end)) (cons 'newText label))))
      (if detail (list (cons 'detail detail)) '())))

  (define (signature-detail name signature)
    (and signature
         (format "~{~a~^ | ~}"
           (map (lambda (clause) (format "(~a~{ ~a~}~a)" name (car clause) (if (cdr clause) (format " . ~a" (cdr clause)) "")))
                signature))))

  (define (completion snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          (list (cons 'isIncomplete #f) (cons 'items (vector)))
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)] [t (document-text doc)]
                 [encoding (snapshot-encoding snap)]
                 [context (cst-cursor-context c offset)]
                 [start (cursor-context-prefix-start context)]
                 [prefix (text-substring t start offset)]
                 [seen (make-hashtable string-hash string=?)]
                 [items '()])
            (define (add! label kind detail)
              (when (and (string-prefix? prefix label) (not (hashtable-contains? seen label)))
                (hashtable-set! seen label #t)
                (set! items (cons (item label kind detail start offset t encoding) items))))
            (when (eq? (cursor-context-region context) 'code)
              (let-values ([(a m) (latest-analysis entry c)])
                (when (and a m (analysis-facts a))
                  (let ([f (analysis-facts a)])
                    (for-each
                      (lambda (b)
                        (when (and (string=? (binder-path b) (facts-path f)) (scope-contains? m b offset))
                          (add! (binder-name b)
                            (if (binder-parameters b) (item-kind function) (item-kind variable))
                            (signature-detail (binder-name b) (binder-parameters b)))))
                      (facts-binders f))
                    (for-each
                      (lambda (b)
                        (when (eq? (keyword-binder-role b) 'definition)
                          (add! (keyword-binder-name b)
                            (if (eq? (keyword-binder-kind b) 'module) (item-kind module) (item-kind keyword)) #f)))
                      (facts-keyword-binders f))
                    (let* ([scope (names-in-scope entry c)]
                           [bound? (names-bound-in-text f scope c (cursor-context-open-lists context))])
                      (for-each
                        (lambda (n)
                          (let ([name (scope-name-name n)] [d (scope-name-documentation n)] [parameters (scope-name-parameters n)])
                            (when (string-prefix? prefix name)
                              (if (bound? name)
                                  (add! name (item-kind variable) #f)
                                  (add! name
                                    (cond
                                      [(or (scope-name-keyword? n) (and d (syntax-category? (documentation-category d))))
                                       (item-kind keyword)]
                                      [(or parameters d) (item-kind function)]
                                      [else (item-kind variable)])
                                    (or (signature-detail name parameters)
                                        (and d (pair? (documentation-forms d)) (car (documentation-forms d)))))))))
                        scope)))))
              (when (and (in-import-spec? c offset) (document-layout doc))
                (for-each
                  (lambda (lf)
                    (when (library-file-root lf)
                      (add! (format "~{~a~^ ~}" (library-file-name lf)) (item-kind module) (library-file-path lf))))
                  (project-layout-library-files (document-layout doc)))))
            (list (cons 'isIncomplete #f)
                  (cons 'items (list->vector (reverse items)))))))))
