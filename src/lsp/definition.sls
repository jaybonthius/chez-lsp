(library (lsp definition)
  (export definition)
  (import (chezscheme) (analysis reader) (analysis path) (lsp protocol) (lsp state)
          (lsp located))

  (define (place->json p origin-tok capabilities encoding t)
    (let ([range (span->json-range (place-text p) encoding (place-start p) (place-end p))])
      (if (client-link-support? capabilities)
          (list (cons 'originSelectionRange (span->json-range t encoding (token-start origin-tok) (token-end origin-tok)))
                (cons 'targetUri (place-uri p))
                (cons 'targetRange range)
                (cons 'targetSelectionRange range))
          (list (cons 'uri (place-uri p)) (cons 'range range)))))

  (define (import-places entry c tok)
    (let* ([spec (import-spec-at c tok)]
           [path (and spec (imported-library-path entry spec))]
           [t (and path (read-disk-text path))])
      (if t (list (list (path->uri path) t)) '())))

  (define (definition snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)] [t (document-text doc)]
                 [encoding (snapshot-encoding snap)] [capabilities (snapshot-capabilities snap)]
                 [tok (cursor-symbol-token c offset)])
            (if (not tok)
                'null
                (let* ([facts (cursor-facts entry tok)]
                       [targets (let loop ([fs facts] [acc '()])
                                  (cond
                                    [(null? fs) (reverse acc)]
                                    [(memp (lambda (x) (target=? x (fact-target (car fs)))) acc) (loop (cdr fs) acc)]
                                    [else (loop (cdr fs) (cons (fact-target (car fs)) acc))]))]
                       [places (apply append (map (lambda (x) (target-places snap entry x)) targets))])
                  (cond
                    [(pair? places)
                     (list->vector (map (lambda (p) (place->json p tok capabilities encoding t)) places))]
                    [(pair? facts) 'null]
                    [else
                     (let ([found (import-places entry c tok)])
                       (cond
                         [(pair? found)
                          (list->vector
                            (map (lambda (u)
                                   (let ([range (span->json-range (cadr u) encoding 0 0)])
                                     (if (client-link-support? capabilities)
                                         (list (cons 'originSelectionRange (span->json-range t encoding (token-start tok) (token-end tok)))
                                               (cons 'targetUri (car u)) (cons 'targetRange range) (cons 'targetSelectionRange range))
                                         (list (cons 'uri (car u)) (cons 'range range)))))
                                 found))]
                         [(refuse-macro-navigation? snap entry c tok)
                          (raise (condition (make-request-failed) (make-who-condition 'definition)
                                   (make-message-condition (snapshot-macro-refusal snap))))]
                         [else 'null]))]))))))))
