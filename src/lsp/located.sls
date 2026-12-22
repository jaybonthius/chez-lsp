(library (lsp located)
  (export
    ;; the token at a cursor and the facts about it
    cursor-symbol-token cursor-facts fact-target target=? target-name target-description
    ;; spans of the analysed text in the snapshot's version
    current-span facts-in-document
    ;; places in files
    place? place-uri place-path place-text place-start place-end place-cst
    target-places key-place binder-place document-place disk-place
    ;; import specs
    import-spec-at imported-library-path
    ;; tokens the expander may have resolved without a fact
    unresolved-code-token? refuse-macro-navigation?)
  (import (chezscheme) (analysis text) (analysis reader) (lsp facts) (analysis path)
          (lsp analysis) (lsp index) (lsp state))

  (define (symbol-token? tok) (and tok (memq (token-kind tok) '(symbol gensym primitive)) #t))

  (define (cursor-symbol-token c offset)
    (let ([here (and (fx< offset (text-length (cst-text c))) (cst-token-at c offset))])
      (cond
        [(symbol-token? here) here]
        [(fx> offset 0)
         (let ([before (cst-token-at c (fx- offset 1))])
           (and (symbol-token? before) (fx= (token-end before) offset) before))]
        [else #f])))

  (define (analysis-text f)
    (cdr (assoc (facts-path f) (facts-file-texts f))))

  ;; A position of an earlier version is used only when no edit touched it
  ;; and the current text holds the same token there.
  (define (current-span entry start end)
    (let ([m (snapshot-entry-good-map entry)] [a (snapshot-entry-good-analysis entry)])
      (and m start end
           (let-values ([(s e) (offset-map-span m start end)])
             (and s
                  (let* ([doc (snapshot-entry-document entry)] [t (document-text doc)])
                    (and (fx<= e (text-length t))
                         (string=? (text-substring t s e) (text-substring (analysis-text (analysis-facts a)) start end))
                         (cons s e))))))))

  ;; A closed file's summary is of the same text, so its spans need no
  ;; mapping. A local binding is known there only by the references to it.
  (define (summary-items entry)
    (let* ([s (snapshot-entry-summary entry)] [doc (snapshot-entry-document entry)] [c (document-cst doc)]
           [locals (let ([t (make-eqv-hashtable)])
                     (for-each (lambda (r)
                                 (let ([x (summary-reference-target r)])
                                   (when (and (local-target? x) (string=? (local-target-path x) (document-path doc)))
                                     (hashtable-set! t (local-target-start x) x))))
                       (file-summary-references s))
                     t)])
      (append
        (map (lambda (r) (cons r (cons (summary-reference-start r) (summary-reference-end r)))) (file-summary-references s))
        (filter values
          (map (lambda (d) (and (summary-definition-key d) (not (summary-definition-generated? d))
                                (cons d (cons (summary-definition-start d) (summary-definition-end d)))))
               (file-summary-definitions s)))
        (filter values
          (map (lambda (x)
                 (let ([tok (cst-token-at c (local-target-start x))])
                   (and tok (cons x (cons (token-start tok) (token-end tok))))))
               (vector->list (hashtable-values locals)))))))

  (define (cursor-facts entry tok)
    (let ([a (snapshot-entry-good-analysis entry)] [m (snapshot-entry-good-map entry)])
      (cond
        [(snapshot-entry-summary entry)
         (map car (filter (lambda (x) (and (fx= (cadr x) (token-start tok)) (fx= (cddr x) (token-end tok))))
                          (summary-items entry)))]
        [(not (and a m (analysis-facts a))) '()]
        [else
          (let ([f (analysis-facts a)])
            (let-values ([(start end) (offset-map-span-back m (token-start tok) (token-end tok))])
              (if (and start
                       (string=? (text-substring (analysis-text f) start end)
                                 (text-substring (document-text (snapshot-entry-document entry)) (token-start tok) (token-end tok))))
                  (filter (lambda (x)
                            (cond
                              [(binder? x) (eqv? (binder-end x) end)]
                              [(keyword-binder? x) (eqv? (keyword-binder-end x) end)]
                              [(reference? x) (eqv? (reference-end x) end)]
                              [(assignment? x) (eqv? (assignment-target-end x) end)]
                              [else #f]))
                          (hashtable-ref (facts-at f) start '()))
                  '())))])))

  (define (fact-target x)
    (cond
      [(reference? x) (reference-target x)]
      [(assignment? x) (assignment-target x)]
      [(summary-reference? x) (summary-reference-target x)]
      [(summary-definition? x) (summary-definition-key x)]
      [else x]))

  (define (target-key t)
    (cond
      [(binder? t) (binder-key t)]
      [(keyword-binder? t) (keyword-binder-key t)]
      [(definition-key? t) t]
      [else #f]))

  ;; Two targets are one binding when they are the same binder, or their
  ;; definition keys are equal, as a library's own export spec names its
  ;; definition by key.
  (define (target=? a b)
    (or (eq? a b)
        (and (local-target? a) (local-target? b)
             (string=? (local-target-path a) (local-target-path b))
             (eqv? (local-target-start a) (local-target-start b))
             (string=? (local-target-name a) (local-target-name b)))
        (let ([ka (target-key a)] [kb (target-key b)])
          (and ka kb (definition-key=? ka kb)))))

  (define (target-name t)
    (cond
      [(binder? t) (binder-name t)]
      [(keyword-binder? t) (keyword-binder-name t)]
      [(definition-key? t) (definition-key-name t)]
      [(local-target? t) (local-target-name t)]
      [(symbol? t) (symbol->string t)]
      [else #f]))

  (define (key-description snap key)
    (define (named? k) (and k (definition-key=? k key)))
    (cond
      [(exists (lambda (entry)
                 (let* ([a (snapshot-entry-good-analysis entry)] [f (and a (analysis-facts a))])
                   (and f (find (lambda (b) (named? (binder-key b))) (facts-binders f)))))
               (snapshot-entries-list snap))
       => (lambda (b) (values (binder-parameters b) (binder-documentation b)))]
      [(let ([s (index-view-summary (snapshot-index snap) (definition-key-path key))])
         (and s (find (lambda (d) (named? (summary-definition-key d))) (file-summary-definitions s))))
       => (lambda (d) (values (summary-definition-parameters d) (summary-definition-documentation d)))]
      [else (values #f #f)]))

  (define (target-description snap t)
    (cond
      [(binder? t) (values (binder-parameters t) (binder-documentation t))]
      [(definition-key? t) (key-description snap t)]
      [else (values #f #f)]))

  (define (facts-in-document entry keep?)
    (let ([a (snapshot-entry-good-analysis entry)])
      (cond
        [(snapshot-entry-summary entry) (filter (lambda (x) (keep? (car x))) (summary-items entry))]
        [(not (and a (analysis-facts a) (snapshot-entry-good-map entry))) '()]
        [else
          (let ([f (analysis-facts a)] [acc '()])
            (vector-for-each
              (lambda (start)
                (for-each
                  (lambda (x)
                    (when (keep? x)
                     (let* ([end (cond
                                  [(binder? x) (binder-end x)]
                                  [(keyword-binder? x) (keyword-binder-end x)]
                                  [(reference? x) (reference-end x)]
                                  [(assignment? x) (assignment-target-end x)]
                                  [else #f])]
                           [span (current-span entry start end)])
                      (when span (set! acc (cons (cons x span) acc))))))
                  (hashtable-ref (facts-at f) start '())))
              (hashtable-keys (facts-at f)))
            acc)])))

  (define-record-type place
    (nongenerative) (sealed #t)
    (fields uri path text start end (mutable cst-cache)))

  (define (place-cst p)
    (or (place-cst-cache p)
        (let ([c (read-cst (place-text p) (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold)))])
          (place-cst-cache-set! p c)
          c)))

  (define (import-spec-at c tok)
    (let-values ([(header specs) (cst-file-header c)])
      (find (lambda (s)
              (let ([n (import-spec-library-node s)])
                (and n (node? n) (fx<= (node-start n) (token-start tok)) (fx<= (token-end tok) (node-end n)))))
            specs)))

  (define (imported-library-path entry spec)
    (let* ([a (snapshot-entry-good-analysis entry)] [f (and a (analysis-facts a))] [s (snapshot-entry-summary entry)])
      (cond
        [f (let ([found (find (lambda (i) (equal? (map symbol->string (library-import-library i))
                                                  (import-spec-library-name spec)))
                              (facts-imports f))])
             (and found (library-import-path found)))]
        [s (let ([found (find (lambda (i) (equal? (map symbol->string (car i)) (import-spec-library-name spec)))
                              (file-summary-imports s))])
             (and found (cdr found)))]
        [else #f])))

  (define (open-document-for snap path)
    (find (lambda (doc) (equal? (document-path doc) path)) (snapshot-open-documents snap)))

  ;; A position computed from a text is shown only in that same text: the
  ;; open document's when it holds it, else the file on disk when it does.
  (define (place-in-text snap path hash start end)
    (let ([doc (open-document-for snap path)])
      (cond
        [(and doc (string=? (text-hash (document-text doc)) hash))
         (make-place (document-uri doc) path (document-text doc) start end (document-cst doc))]
        [doc #f]
        [else
         (let ([t (read-disk-text path)])
           (and t (string=? (text-hash t) hash) (fx<= end (text-length t))
                (make-place (path->uri path) path t start end #f)))])))

  (define (disk-place path t start end)
    (make-place (path->uri path) path t start end #f))

  (define (document-place entry start end)
    (let ([doc (snapshot-entry-document entry)])
      (make-place (document-uri doc) (document-path doc) (document-text doc) start end (document-cst doc))))

  (define (analysed-place snap entry path start end)
    (let* ([a (snapshot-entry-good-analysis entry)] [f (analysis-facts a)])
      (if (string=? path (facts-path f))
          (let ([span (current-span entry start end)])
            (and span (document-place entry (car span) (cdr span))))
          (let ([t (cond [(assoc path (facts-file-texts f)) => cdr] [else #f])])
            (and t (place-in-text snap path (text-hash t) start end))))))

  (define (binder-place snap entry b)
    (let-values ([(path start end origin)
                  (cond
                    [(binder? b) (values (binder-path b) (binder-start b) (binder-end b) (binder-origin b))]
                    [else (values (keyword-binder-path b) (keyword-binder-start b) (keyword-binder-end b)
                                  (keyword-binder-origin b))])])
      (cond
        [start (analysed-place snap entry path start end)]
        [origin (analysed-place snap entry (origin-path origin) (origin-start origin) (origin-end origin))]
        [else #f])))

  (define (key-place snap entry k)
    (and (definition-key-start k)
         (let* ([a (snapshot-entry-good-analysis entry)] [f (and a (analysis-facts a))])
           (if (and f (string=? (definition-key-path k) (facts-path f))
                    (string=? (definition-key-hash k) (facts-text-hash f)))
               (analysed-place snap entry (definition-key-path k) (definition-key-start k) (definition-key-end k))
               (place-in-text snap (definition-key-path k) (definition-key-hash k)
                 (definition-key-start k) (definition-key-end k))))))

  (define (target-places snap entry t)
    (cond
      [(or (binder? t) (keyword-binder? t)) (let ([p (binder-place snap entry t)]) (if p (list p) '()))]
      [(definition-key? t) (let ([p (key-place snap entry t)]) (if p (list p) '()))]
      [(local-target? t)
       (let* ([doc (snapshot-entry-document entry)] [tok (cst-token-at (document-cst doc) (local-target-start t))])
         (if (and tok (equal? (local-target-path t) (document-path doc)))
             (list (document-place entry (token-start tok) (token-end tok)))
             '()))]
      [else '()]))

  ;; A token outside quoted data, in a form that expanded completely, that
  ;; has no fact: in a stock analysis it may be a keyword the expander
  ;; resolved without leaving a trace.
  (define (unresolved-code-token? entry c tok)
    (let ([a (snapshot-entry-good-analysis entry)])
      (and a (analysis-facts a) (snapshot-entry-good-map entry)
           (not (cst-quoted-data? c tok))
           (let-values ([(start end) (offset-map-span-back (snapshot-entry-good-map entry) (token-start tok) (token-end tok))])
             (and start
                  (exists (lambda (form) (fx<= (car form) start end (cdr form)))
                          (facts-completed-forms (analysis-facts a))))))))

  (define (refuse-macro-navigation? snap entry c tok)
    (and (snapshot-macro-refusal snap) (unresolved-code-token? entry c tok))))
