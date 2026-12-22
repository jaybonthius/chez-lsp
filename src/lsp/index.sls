(library (lsp index)
  (export
    ;; summaries of one file's analysis
    facts->summaries failed-summary
    file-summary? file-summary-path file-summary-hash file-summary-kind file-summary-library file-summary-status
    file-summary-definitions file-summary-references file-summary-accounted file-summary-imports
    file-summary-includes file-summary-dependencies file-summary-errors file-summary-syntactic
    summary-definition? summary-definition-name summary-definition-key summary-definition-role
    summary-definition-parameters summary-definition-documentation summary-definition-start
    summary-definition-end summary-definition-generated? summary-definition-listed?
    summary-reference? summary-reference-start summary-reference-end summary-reference-target
    local-target? local-target-path local-target-start local-target-name
    syntactic-definition? make-syntactic-definition syntactic-definition-name syntactic-definition-kind
    syntactic-definition-start syntactic-definition-end
    summary-error? diagnostic->summary-error summary-error-path summary-error-rule summary-error-start summary-error-end
    summary-error-message
    dependency? make-dependency dependency-path dependency-hash dependency-stamp
    ;; the index, owned by one thread
    make-index index? index-update! index-remove! index-expect! index-view index-includers
    ;; views, shared with any thread
    index-view? index-view-summary index-view-files index-view-complete? index-view-expects?
    index-view-references-to index-view-importers)
  (import (chezscheme) (lsp facts) (analysis diagnostic))

  (define-record-type summary-definition
    (nongenerative) (sealed #t)
    (fields name key role parameters documentation start end generated? listed?))

  ;; A local binding is known across two analyses of one text by its
  ;; token, as its id is fresh in every run.
  (define-record-type local-target
    (nongenerative) (sealed #t)
    (fields path start name))

  (define-record-type summary-reference
    (nongenerative) (sealed #t)
    (fields start end target))

  (define-record-type syntactic-definition
    (nongenerative) (sealed #t)
    (fields name kind start end))

  (define-record-type summary-error
    (nongenerative) (sealed #t)
    (fields path rule start end message))

  (define (diagnostic->summary-error path d)
    (make-summary-error path (diagnostic-rule d) (diagnostic-start d) (diagnostic-end d) (diagnostic-message d)))

  ;; The stamp is #f for a text given in place of the file, which no change
  ;; on disk makes stale.
  (define-record-type dependency
    (nongenerative) (sealed #t)
    (fields path hash stamp))

  (define-record-type file-summary
    (nongenerative) (sealed #t)
    (fields path hash kind library status definitions references accounted imports includes dependencies
            errors syntactic))

  (define (local-target-of t)
    (cond
      [(binder? t)
       (make-local-target (binder-path t) (or (binder-start t) (let ([o (binder-origin t)]) (and o (origin-start o))))
         (binder-name t))]
      [(keyword-binder? t)
       (make-local-target (keyword-binder-path t)
         (or (keyword-binder-start t) (let ([o (keyword-binder-origin t)]) (and o (origin-start o))))
         (keyword-binder-name t))]
      [else t]))

  (define (summary-target t)
    (cond
      [(and (binder? t) (binder-key t)) (binder-key t)]
      [(and (keyword-binder? t) (keyword-binder-key t)) (keyword-binder-key t)]
      [else (local-target-of t)]))

  ;; A generated definition is listed only when a token references it or
  ;; the library exports it, so the temporaries and descriptors that
  ;; definition macros make stay out.
  (define (facts->summaries f path hash kind status includes dependencies errors syntactic exported)
    (define referenced-keys (filter definition-key? (map reference-target (facts-references f))))
    (define (referenced? b key)
      (or (exists (lambda (r) (eq? (reference-target r) b)) (facts-references f))
          (and key (exists (lambda (k) (definition-key=? k key)) referenced-keys))))
    (define (summary-of file file-hash file-kind file-errors file-syntactic)
      (make-file-summary file file-hash file-kind (and (eq? file-kind 'library) (facts-library-name f)) status
        (filter values
          (append
            (map (lambda (b)
                   (and (memq (binder-role b) '(definition top-level)) (string=? (binder-path b) file)
                        (let ([o (binder-origin b)])
                          (and (or (binder-start b) o)
                               (make-summary-definition (binder-name b) (binder-key b) (binder-role b)
                                 (binder-parameters b) (binder-documentation b)
                                 (or (binder-start b) (origin-start o)) (or (binder-end b) (origin-end o))
                                 (not (binder-start b))
                                 (or (binder-start b) (referenced? b (binder-key b)) (member (binder-name b) exported)))))))
                 (facts-binders f))
            (map (lambda (b)
                   (and (eq? (keyword-binder-role b) 'definition) (string=? (keyword-binder-path b) file)
                        (let ([o (keyword-binder-origin b)])
                          (and (or (keyword-binder-start b) o)
                               (make-summary-definition (keyword-binder-name b) (keyword-binder-key b)
                                 (keyword-binder-kind b) #f #f
                                 (or (keyword-binder-start b) (origin-start o)) (or (keyword-binder-end b) (origin-end o))
                                 (not (keyword-binder-start b))
                                 (or (keyword-binder-start b) (referenced? b (keyword-binder-key b))
                                     (member (keyword-binder-name b) exported)))))))
                 (facts-keyword-binders f))))
        (append
          (map (lambda (r) (make-summary-reference (reference-start r) (reference-end r) (summary-target (reference-target r))))
               (filter (lambda (r) (string=? (reference-path r) file)) (facts-references f)))
          (map (lambda (a) (make-summary-reference (assignment-target-start a) (assignment-target-end a)
                             (summary-target (assignment-target a))))
               (filter (lambda (a) (and (string=? (assignment-path a) file) (assignment-target-start a)))
                       (facts-assignments f))))
        (append
          (map (lambda (b) (cons (binder-start b) (binder-end b)))
               (filter (lambda (b) (and (binder-start b) (string=? (binder-path b) file))) (facts-binders f)))
          (map (lambda (b) (cons (keyword-binder-start b) (keyword-binder-end b)))
               (filter (lambda (b) (and (keyword-binder-start b) (string=? (keyword-binder-path b) file)))
                       (facts-keyword-binders f)))
          (map (lambda (k) (cons (call-head-start k) (call-head-end k)))
               (filter (lambda (k) (and (call-head-start k) (string=? (call-path k) file))) (facts-calls f))))
        (if (string=? file path)
            (map (lambda (i) (cons (library-import-library i) (library-import-path i))) (facts-imports f))
            '())
        (if (string=? file path) (map car includes) '())
        dependencies
        file-errors
        file-syntactic))
    (cons (summary-of path hash kind errors syntactic)
          (map (lambda (i) (summary-of (car i) (cdr i) 'include '() '())) includes)))

  ;; imports names, from the text, the libraries a file that did not
  ;; analyse imports, so it is still known as their importer.
  (define (failed-summary path hash kind imports dependencies errors syntactic)
    (make-file-summary path hash kind #f 'failed '() '() '() imports '() dependencies errors syntactic))

  ;; A view copies every summary, so the owning thread asks the index itself
  ;; what it needs for each file indexed; a view per file would make
  ;; indexing quadratic.
  (define-record-type index
    (nongenerative) (sealed #t)
    (fields summaries expected includer-table (mutable cached-view))
    (protocol
      (lambda (new)
        (lambda ()
          (new (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
               (make-hashtable string-hash string=?) #f)))))

  (define-record-type (view make-index-view index-view?)
    (nongenerative) (sealed #t)
    (fields (immutable summaries index-view-summaries) (immutable expected index-view-expected)))

  (define (check-index who ix)
    (unless (index? ix) (assertion-violationf who "~s is not an index" ix)))

  (define (forget-includes! ix path)
    (let ([old (hashtable-ref (index-summaries ix) path #f)])
      (when old
        (for-each
          (lambda (included)
            (let ([remaining (remove path (hashtable-ref (index-includer-table ix) included '()))])
              (if (null? remaining)
                  (hashtable-delete! (index-includer-table ix) included)
                  (hashtable-set! (index-includer-table ix) included remaining))))
          (file-summary-includes old)))))

  (define (index-update! ix summary)
    (check-index 'index-update! ix)
    (unless (file-summary? summary) (assertion-violationf 'index-update! "~s is not a file summary" summary))
    (let ([path (file-summary-path summary)])
      (forget-includes! ix path)
      (for-each (lambda (included) (hashtable-update! (index-includer-table ix) included (lambda (l) (cons path l)) '()))
        (file-summary-includes summary)))
    (hashtable-set! (index-summaries ix) (file-summary-path summary) summary)
    (hashtable-delete! (index-expected ix) (file-summary-path summary))
    (index-cached-view-set! ix #f))

  (define (index-remove! ix path)
    (check-index 'index-remove! ix)
    (forget-includes! ix path)
    (hashtable-delete! (index-summaries ix) path)
    (hashtable-delete! (index-expected ix) path)
    (index-cached-view-set! ix #f))

  (define (index-expect! ix path expected?)
    (check-index 'index-expect! ix)
    (if expected?
        (hashtable-set! (index-expected ix) path #t)
        (hashtable-delete! (index-expected ix) path))
    (index-cached-view-set! ix #f))

  (define (index-view ix)
    (check-index 'index-view ix)
    (or (index-cached-view ix)
        (let ([v (make-index-view (hashtable-copy (index-summaries ix) #f) (hashtable-copy (index-expected ix) #f))])
          (index-cached-view-set! ix v)
          v)))

  (define (index-includers ix path)
    (check-index 'index-includers ix)
    (hashtable-ref (index-includer-table ix) path '()))

  (define (index-view-summary v path) (hashtable-ref (index-view-summaries v) path #f))

  (define (index-view-files v) (vector->list (hashtable-keys (index-view-summaries v))))

  (define (index-view-complete? v) (fx= (hashtable-size (index-view-expected v)) 0))

  (define (index-view-expects? v path) (hashtable-contains? (index-view-expected v) path))

  (define (index-view-references-to v key)
    (filter (lambda (e) (pair? (cdr e)))
      (map (lambda (s)
             (cons s (filter (lambda (r) (let ([t (summary-reference-target r)])
                                           (and (definition-key? t) (definition-key=? t key))))
                             (file-summary-references s))))
           (vector->list (hashtable-values (index-view-summaries v))))))

  ;; A library that re-exports another passes its bindings on, so the
  ;; importers are the closure of the imports.
  ;; A file whose analysis failed names its imports without paths, so it
  ;; counts as an importer of every library of that name.
  (define (index-view-importers v library-path)
    (let ([importers-of (make-hashtable string-hash string=?)] [seen (make-hashtable string-hash string=?)]
          [path-of-name (make-hashtable equal-hash equal?)])
      (vector-for-each
        (lambda (s) (when (file-summary-library s) (hashtable-update! path-of-name (file-summary-library s) (lambda (l) (cons (file-summary-path s) l)) '())))
        (hashtable-values (index-view-summaries v)))
      (vector-for-each
        (lambda (s)
          (for-each
            (lambda (i)
              (for-each
                (lambda (p) (hashtable-update! importers-of p (lambda (l) (cons (file-summary-path s) l)) '()))
                (if (cdr i) (list (cdr i)) (hashtable-ref path-of-name (car i) '()))))
            (file-summary-imports s)))
        (hashtable-values (index-view-summaries v)))
      (let loop ([queue (list library-path)])
        (unless (null? queue)
          (loop (fold-left
                  (lambda (acc p)
                    (if (hashtable-contains? seen p) acc (begin (hashtable-set! seen p #t) (cons p acc))))
                  (cdr queue)
                  (hashtable-ref importers-of (car queue) '())))))
      (hashtable-delete! seen library-path)
      (list-sort string<? (vector->list (hashtable-keys seen))))))
