(library (lsp outline)
  (export document-symbols syntactic-definitions symbol-kind->json)
  (import (chezscheme) (analysis text) (analysis reader) (lsp facts) (analysis config)
          (lsp analysis) (lsp index) (lsp protocol) (lsp state) (lsp located))

  (define-enumeration symbol-kind (module class function variable constant) symbol-kind-set)

  (define (symbol-kind->json k)
    (case k [(module) 2] [(class) 5] [(function) 12] [(variable) 13] [else 14]))

  (define-record-type outline-entry
    (nongenerative) (sealed #t)
    (fields name (mutable kind) start end name-start name-end (mutable children)))

  (define (datum-start x) (if (token? x) (token-start x) (node-start x)))
  (define (datum-end x) (if (token? x) (token-end x) (node-end x)))

  (define (list-node? x) (and (node? x) (eq? (node-kind x) 'list)))

  (define (head-name c x)
    (and (list-node? x) (let ([h (node-head-token x)]) (and h (symbol-token-name c h)))))

  (define (form-name c x)
    (let ([data (node-data x)])
      (and (fx> (vector-length data) 1)
           (let ([second (vector-ref data 1)])
             (cond
               [(and (token? second) (memq (token-kind second) '(symbol gensym)))
                (name-and-datum (symbol-token-name c second) second)]
               [(and (list-node? second) (fx> (vector-length (node-data second)) 0)
                     (token? (vector-ref (node-data second) 0)))
                (let ([t (vector-ref (node-data second) 0)])
                  (name-and-datum (symbol-token-name c t) t))]
               [(list-node? second)
                (name-and-datum (format "~a" (text-substring (cst-text c) (node-start second) (node-end second))) second)]
               [else #f])))))

  (define (name-and-datum name x) (and name (cons name x)))

  (define (kind-of head x)
    (cond
      [(member head '("library" "module")) (symbol-kind module)]
      [(member head '("define-record-type" "define-record" "define-condition-type" "define-ftype")) (symbol-kind class)]
      [(and (string=? head "define") (fx> (vector-length (node-data x)) 1) (list-node? (vector-ref (node-data x) 1)))
       (symbol-kind function)]
      [(member head '("define" "define-values")) (symbol-kind variable)]
      [else (symbol-kind constant)]))

  ;; The forms are recognised by name, because the outline must work on text
  ;; that does not read or expand; facts only add to it.
  (define (syntactic-entries c forms definition-forms)
    (filter values
      (map (lambda (x)
             (let ([head (head-name c x)])
               (and head (member head definition-forms)
                    (let ([named (form-name c x)])
                      (and named
                           (make-outline-entry (car named) (kind-of head x) (node-start x) (node-end x)
                             (datum-start (cdr named)) (datum-end (cdr named))
                             (if (member head '("library" "module"))
                                 (syntactic-entries c (cddr (vector->list (node-data x))) definition-forms)
                                 '())))))))
           (filter list-node? forms))))

  (define (syntactic-definitions c definition-forms)
    (map (lambda (e) (make-syntactic-definition (outline-entry-name e) (outline-entry-kind e) (outline-entry-name-start e) (outline-entry-name-end e)))
         (all-entries (syntactic-entries c (map top-level-form-node (vector->list (cst-top-level-forms c))) definition-forms))))

  (define (all-entries entries)
    (apply append (map (lambda (e) (cons e (all-entries (outline-entry-children e)))) entries)))

  ;; A definition a macro made without a position is listed at the macro use
  ;; only when it is exported or referenced, so a define-values temporary or
  ;; a record type's descriptor stays out.
  (define (fact-entries snap entry known)
    (let ([a (snapshot-entry-good-analysis entry)])
      (if (not (and a (analysis-facts a) (snapshot-entry-good-map entry)))
          '()
          (let* ([f (analysis-facts a)]
                 [path (facts-path f)]
                 [referenced (let ([t (make-eq-hashtable)])
                               (for-each (lambda (r) (hashtable-set! t (reference-target r) #t)) (facts-references f))
                               t)]
                 [referenced-keys (filter definition-key? (map reference-target (facts-references f)))]
                 [referenced? (lambda (b)
                                (or (hashtable-contains? referenced b)
                                    (and (binder-key b)
                                         (exists (lambda (k) (definition-key=? k (binder-key b))) referenced-keys))))]
                 [known-at (lambda (start) (find (lambda (e) (fx= (outline-entry-name-start e) start)) known))])
            (filter values
              (append
                (map (lambda (b)
                       (and (eq? (binder-role b) 'definition) (string=? (binder-path b) path)
                            (let-values ([(start end origin)
                                          (cond
                                            [(binder-start b) (values (binder-start b) (binder-end b) #f)]
                                            [(and (binder-origin b) (referenced? b)
                                                  (string=? (origin-path (binder-origin b)) path))
                                             (values (origin-start (binder-origin b)) (origin-end (binder-origin b)) #t)]
                                            [else (values #f #f #f)])])
                              (let* ([span (and start (current-span entry start end))]
                                     [known-entry (and span (not origin) (known-at (car span)))])
                                (when (and known-entry (binder-parameters b))
                                  (outline-entry-kind-set! known-entry (symbol-kind function)))
                                (and span (not known-entry)
                                     (make-outline-entry (binder-name b)
                                       (if (binder-parameters b) (symbol-kind function) (symbol-kind variable))
                                       (car span) (cdr span) (car span) (if origin (car span) (cdr span)) '()))))))
                     (facts-binders f))
                (map (lambda (b)
                       (and (eq? (keyword-binder-role b) 'definition) (string=? (keyword-binder-path b) path)
                            (let-values ([(start end origin)
                                          (cond
                                            [(keyword-binder-start b) (values (keyword-binder-start b) (keyword-binder-end b) #f)]
                                            [(and (keyword-binder-origin b) (hashtable-contains? referenced b)
                                                  (string=? (origin-path (keyword-binder-origin b)) path))
                                             (values (origin-start (keyword-binder-origin b)) (origin-end (keyword-binder-origin b)) #t)]
                                            [else (values #f #f #f)])])
                              (let ([span (and start (current-span entry start end))])
                                (and span (not (and (not origin) (known-at (car span))))
                                     (make-outline-entry (keyword-binder-name b)
                                       (if (eq? (keyword-binder-kind b) 'module) (symbol-kind module) (symbol-kind constant))
                                       (car span) (cdr span) (car span) (if origin (car span) (cdr span)) '()))))))
                     (facts-keyword-binders f))))))))

  (define (insert-entry entries e)
    (let ([parent (find (lambda (p) (and (fx<= (outline-entry-start p) (outline-entry-start e))
                                         (fx<= (outline-entry-end e) (outline-entry-end p))
                                         (not (eq? p e))))
                        entries)])
      (if parent
          (begin (outline-entry-children-set! parent (insert-entry (outline-entry-children parent) e)) entries)
          (append entries (list e)))))

  (define (sorted entries)
    (map (lambda (e) (outline-entry-children-set! e (sorted (outline-entry-children e))) e)
         (list-sort (lambda (a b) (fx< (outline-entry-start a) (outline-entry-start b))) entries)))

  (define (document-symbols snap uri)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)] [t (document-text doc)]
                 [encoding (snapshot-encoding snap)]
                 [config (document-config doc)]
                 [syntactic (syntactic-entries c (map top-level-form-node (vector->list (cst-top-level-forms c)))
                              (if config (config-definition-forms config) '()))]
                 [entries (sorted (fold-left insert-entry syntactic (fact-entries snap entry (all-entries syntactic))))])
            (if (client-hierarchical-symbols? (snapshot-capabilities snap))
                (list->vector
                  (let json ([es entries])
                    (map (lambda (e)
                           (list (cons 'name (outline-entry-name e))
                                 (cons 'kind (symbol-kind->json (outline-entry-kind e)))
                                 (cons 'range (span->json-range t encoding (outline-entry-start e) (outline-entry-end e)))
                                 (cons 'selectionRange
                                   (span->json-range t encoding (outline-entry-name-start e) (outline-entry-name-end e)))
                                 (cons 'children (list->vector (json (outline-entry-children e))))))
                         es)))
                (list->vector
                  (let flat ([es entries] [container #f])
                    (apply append
                      (map (lambda (e)
                             (cons (append
                                     (list (cons 'name (outline-entry-name e))
                                           (cons 'kind (symbol-kind->json (outline-entry-kind e)))
                                           (cons 'location
                                             (list (cons 'uri uri)
                                                   (cons 'range (span->json-range t encoding (outline-entry-start e)
                                                                  (outline-entry-end e))))))
                                     (if container (list (cons 'containerName container)) '()))
                                   (flat (outline-entry-children e) (outline-entry-name e))))
                           es))))))))))
