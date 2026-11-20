(library (lsp references)
  (export references cursor-targets target-key)
  (import (chezscheme) (analysis text) (lsp facts) (lsp index) (lsp protocol)
          (lsp state) (lsp located))

  ;; A built-in binding has no definition in the workspace to find uses of
  ;; or rename.
  (define (cursor-targets entry tok)
    (let loop ([fs (cursor-facts entry tok)] [acc '()])
      (cond
        [(null? fs) (reverse acc)]
        [(let ([t (fact-target (car fs))]) (or (symbol? t) (eq? t 'builtin))) (loop (cdr fs) acc)]
        [(exists (lambda (x) (target=? x (fact-target (car fs)))) acc) (loop (cdr fs) acc)]
        [else (loop (cdr fs) (cons (fact-target (car fs)) acc))])))

  (define (target-key t)
    (cond
      [(binder? t) (binder-key t)]
      [(keyword-binder? t) (keyword-binder-key t)]
      [(definition-key? t) t]
      [else #f]))

  (define (use? x) (or (reference? x) (assignment? x) (summary-reference? x)))

  (define (place->location p encoding)
    (list (cons 'uri (place-uri p)) (cons 'range (span->json-range (place-text p) encoding (place-start p) (place-end p)))))

  ;; A position is shown only in the text it was found in: an open
  ;; document's from its own analysis, mapped to the client's text, and any
  ;; other file's from the index while the file still holds that text.
  (define (key-uses snap here key cancelled?)
    (let ([open-paths (filter values (map document-path (snapshot-open-documents snap)))])
      (append
        (apply append
          (map (lambda (entry)
                 (cancelled?)
                 (map (lambda (x+span) (document-place entry (cadr x+span) (cddr x+span)))
                      (facts-in-document entry
                        (lambda (x) (and (use? x) (let ([k (target-key (fact-target x))]) (and k (definition-key=? k key))))))))
               (snapshot-entries-list snap)))
        (apply append
          (map (lambda (s+refs)
                 (cancelled?)
                 (let ([s (car s+refs)])
                   (if (member (file-summary-path s) open-paths)
                       '()
                       (summary-places s (map (lambda (r) (cons (summary-reference-start r) (summary-reference-end r)))
                                              (cdr s+refs))))))
               (index-view-references-to (snapshot-index snap) key))))))

  (define (summary-places s spans)
    (let ([t (read-disk-text (file-summary-path s))])
      (if (and t (string=? (text-hash t) (file-summary-hash s)))
          (map (lambda (span) (disk-place (file-summary-path s) t (car span) (cdr span))) spans)
          '())))

  (define (local-uses entry t)
    (map (lambda (x+span) (document-place entry (cadr x+span) (cddr x+span)))
         (facts-in-document entry (lambda (x) (and (use? x) (target=? t (fact-target x)))))))

  (define (references snap uri offset include-declaration? cancelled?)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)]
                 [tok (cursor-symbol-token c offset)]
                 [targets (if tok (cursor-targets entry tok) '())])
            (cond
              [(pair? targets)
               (let ([seen (make-hashtable equal-hash equal?)] [encoding (snapshot-encoding snap)])
                 (list->vector
                   (filter values
                     (map (lambda (p)
                            (let ([k (list (place-uri p) (place-start p) (place-end p))])
                              (and (not (hashtable-contains? seen k))
                                   (begin (hashtable-set! seen k #t) (place->location p encoding)))))
                          (apply append
                            (map (lambda (t)
                                   (append
                                     (if include-declaration? (target-places snap entry t) '())
                                     (let ([key (target-key t)])
                                       (if key (key-uses snap entry key cancelled?) (local-uses entry t)))))
                                 targets))))))]
              [(and tok (refuse-macro-navigation? snap entry c tok))
               (raise (condition (make-request-failed) (make-who-condition 'references)
                        (make-message-condition (snapshot-macro-refusal snap))))]
              [else 'null]))))))
