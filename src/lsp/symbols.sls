(library (lsp symbols)
  (export workspace-symbols)
  (import (chezscheme) (analysis text) (lsp facts) (analysis config)
          (lsp analysis) (lsp index) (lsp protocol) (lsp state)
          (lsp located) (lsp outline))

  (define result-limit 500)

  (define-record-type candidate
    (nongenerative) (sealed #t)
    (fields name kind path library start end))

  (define (definition-kind role parameters)
    (case role
      [(module) 'module]
      [(macro) 'constant]
      [else (if parameters 'function 'variable)]))

  (define (string-search s part)
    (let ([n (string-length s)] [m (string-length part)])
      (let loop ([i 0])
        (cond
          [(fx> (fx+ i m) n) #f]
          [(string=? (substring s i (fx+ i m)) part) i]
          [else (loop (fx+ i 1))]))))

  ;; Exact matches first, then those that start with the query, then any
  ;; that contain it; case matters, as it does to Chez.
  (define (match-rank query name)
    (cond
      [(string=? query name) 0]
      [(eqv? (string-search name query) 0) 1]
      [(string-search name query) 2]
      [else #f]))

  ;; The definitions the outline's table recognises add those the
  ;; expansion did not report, such as a library whose analysis failed.
  (define (with-syntactic facts-candidates syntactic path library)
    (append facts-candidates
            (filter values
              (map (lambda (d)
                     (and (not (exists (lambda (c) (eqv? (candidate-start c) (syntactic-definition-start d))) facts-candidates))
                          (make-candidate (syntactic-definition-name d) (syntactic-definition-kind d) path library
                            (syntactic-definition-start d) (syntactic-definition-end d))))
                   syntactic))))

  (define (summary-candidates s)
    (with-syntactic
      (filter values
        (map (lambda (d)
               (and (summary-definition-listed? d)
                    (make-candidate (summary-definition-name d)
                      (definition-kind (summary-definition-role d) (summary-definition-parameters d))
                      (file-summary-path s) (file-summary-library s)
                      (summary-definition-start d) (summary-definition-end d))))
             (file-summary-definitions s)))
      (file-summary-syntactic s) (file-summary-path s) (file-summary-library s)))

  (define (document-candidates entry)
    (let* ([doc (snapshot-entry-document entry)] [a (snapshot-entry-good-analysis entry)]
           [f (and a (analysis-facts a))] [path (document-path doc)] [library (and f (facts-library-name f))]
           [listed (if f
                       (filter values
                         (append
                           (map (lambda (b)
                                  (and (memq (binder-role b) '(definition top-level)) (binder-start b)
                                       (string=? (binder-path b) path)
                                       (let ([span (current-span entry (binder-start b) (binder-end b))])
                                         (and span (make-candidate (binder-name b) (definition-kind 'definition (binder-parameters b))
                                                     path library (car span) (cdr span))))))
                                (facts-binders f))
                           (map (lambda (b)
                                  (and (eq? (keyword-binder-role b) 'definition) (keyword-binder-start b)
                                       (string=? (keyword-binder-path b) path)
                                       (let ([span (current-span entry (keyword-binder-start b) (keyword-binder-end b))])
                                         (and span (make-candidate (keyword-binder-name b)
                                                     (definition-kind (keyword-binder-kind b) #f) path library
                                                     (car span) (cdr span))))))
                                (facts-keyword-binders f))))
                       '())])
      (with-syntactic listed
        (syntactic-definitions (document-cst doc) (if (document-config doc) (config-definition-forms (document-config doc)) '()))
        path library)))

  (define (workspace-symbols snap query cancelled?)
    (let* ([entries (filter (lambda (e) (document-path (snapshot-entry-document e))) (snapshot-entries-list snap))]
           [open (map (lambda (e) (cons (document-path (snapshot-entry-document e)) e)) entries)]
           [view (snapshot-index snap)]
           [candidates
            (append
              (apply append (map (lambda (e) (cancelled?) (document-candidates e)) entries))
              (apply append
                (map (lambda (path)
                       (if (assoc path open) '() (summary-candidates (index-view-summary view path))))
                     (index-view-files view))))]
           [ranked (list-sort
                     (lambda (a b)
                       (or (< (car a) (car b))
                           (and (= (car a) (car b))
                                (let ([x (cdr a)] [y (cdr b)])
                                  (or (string<? (candidate-name x) (candidate-name y))
                                      (and (string=? (candidate-name x) (candidate-name y))
                                           (or (string<? (candidate-path x) (candidate-path y))
                                               (and (string=? (candidate-path x) (candidate-path y))
                                                    (< (candidate-start x) (candidate-start y))))))))))
                     (filter car (map (lambda (c) (cons (match-rank query (candidate-name c)) c)) candidates)))]
           [chosen (let loop ([l ranked] [n 0] [acc '()])
                     (if (or (null? l) (= n result-limit)) (reverse acc) (loop (cdr l) (+ n 1) (cons (cdar l) acc))))]
           [texts (make-hashtable string-hash string=?)]
           [encoding (snapshot-encoding snap)])
      (define (location c)
        (let ([e (assoc (candidate-path c) open)])
          (if e
              (let ([doc (snapshot-entry-document (cdr e))])
                (list (cons 'uri (document-uri doc))
                      (cons 'range (span->json-range (document-text doc) encoding (candidate-start c) (candidate-end c)))))
              (let* ([s (index-view-summary view (candidate-path c))]
                     [t (or (hashtable-ref texts (candidate-path c) #f)
                            (let ([t (read-disk-text (candidate-path c))])
                              (hashtable-set! texts (candidate-path c) (and t (string=? (text-hash t) (file-summary-hash s)) t))
                              (hashtable-ref texts (candidate-path c) #f)))])
                (and t (fx<= (candidate-end c) (text-length t))
                     (list (cons 'uri (place-uri (disk-place (candidate-path c) t 0 0)))
                           (cons 'range (span->json-range t encoding (candidate-start c) (candidate-end c)))))))))
      (list->vector
        (filter values
          (map (lambda (c)
                 (cancelled?)
                 (let ([l (location c)])
                   (and l
                        (append
                          (list (cons 'name (candidate-name c))
                                (cons 'kind (symbol-kind->json (candidate-kind c)))
                                (cons 'location l))
                          (if (candidate-library c)
                              (list (cons 'containerName (format "(~{~a~^ ~})" (candidate-library c))))
                              '())))))
               chosen))))))
