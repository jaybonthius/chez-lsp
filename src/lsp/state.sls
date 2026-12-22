(library (lsp state)
  (export
    ;; documents
    document? document-uri document-path document-generation document-version document-text
    document-config document-layout document-cst document-with-changes document-with-project
    make-disk-document make-closed-document read-disk-text
    ;; the document table
    make-document-table document-table? open-document! close-document! document-entry-for
    document-table-entries
    document-entry? document-entry-document document-entry-out-of-sync?
    document-entry-diagnostics-pending? document-entry-published-version
    document-entry-published-diagnostics
    document-entry-update! document-entry-mark-out-of-sync! document-entry-diagnostics-scheduled!
    document-entry-diagnostics-finished! document-entry-published!
    document-entry-config document-entry-config-set! document-entry-analysis
    document-entry-analysis-version document-entry-install-analysis!
    document-entry-retain-version! document-entry-version-map document-entry-analysis-map
    document-entry-contributions document-entry-contributions-set!
    document-entry-analysable? document-entry-analysable?-set!
    document-entry-good-analysis document-entry-names-analysis document-entry-good-version document-entry-install-repaired!
    ;; snapshots
    take-snapshot snapshot? snapshot-document snapshot-encoding snapshot-capabilities snapshot-entry-for
    snapshot-macro-refusal snapshot-open-documents snapshot-index snapshot-roots snapshot-entries-list
    snapshot-with-closed-document
    snapshot-entry? snapshot-entry-document snapshot-entry-good-analysis snapshot-entry-good-map
    snapshot-entry-repaired-analysis snapshot-entry-repaired-map snapshot-entry-summary)
  (import (chezscheme) (analysis text) (analysis reader) (analysis threads)
          (analysis config) (lsp analysis) (analysis document) (lsp facts) (lsp index) (lsp protocol))

  (define-record-type document
    (nongenerative) (sealed #t)
    (fields uri path generation version text config layout cst-cell))

  (define (new-document uri path generation version text config layout)
    (make-document uri path generation version text config layout (make-once-cell)))

  (define (make-disk-document path text config layout)
    (new-document path path 0 0 text config layout))

  (define (make-closed-document uri path text config)
    (new-document uri path 0 0 text config #f))

  (define (read-disk-text path)
    (guard (c [(i/o-error? c) #f])
      (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
        (make-text (decode-source-bytes (if (eof-object? bv) (make-bytevector 0) bv))))))

  (define unconfigured (default-project-config "/"))

  ;; Only request and task threads call this, never the thread every
  ;; message waits on.
  (define (document-cst doc)
    (once-cell-force (document-cst-cell doc)
      (lambda ()
        (read-document (or (document-config doc) unconfigured) (or (document-path doc) (document-uri doc))
          (document-text doc)))))

  (define (document-with-project doc config layout)
    (new-document (document-uri doc) (document-path doc) (document-generation doc) (document-version doc)
      (document-text doc) config layout))

  ;; A change without a range is recorded as the one edit between the two
  ;; texts, so positions outside the changed region still map.
  (define (document-with-changes doc changes encoding version)
    (let loop ([changes changes] [text (document-text doc)] [edits '()])
      (if (null? changes)
          (values (new-document (document-uri doc) (document-path doc) (document-generation doc) version text
                    (document-config doc) (document-layout doc))
                  (reverse edits))
          (let* ([change (car changes)]
                 [replacement (json-check string? (json-ref change 'text) "the text of a change")]
                 [range (json-ref change 'range 'null)])
            (if (eq? range 'null)
                (let ([edit (text-difference-edit (text-string text) replacement)])
                  (loop (cdr changes) (text-apply-edit text edit) (cons edit edits)))
                (let-values ([(start end) (json-range->span/strict text encoding range)])
                  (if start
                      (let ([edit (make-text-edit start end replacement)])
                        (loop (cdr changes) (text-apply-edit text edit) (cons edit edits)))
                      (values #f #f))))))))

  (define-record-type document-entry
    (nongenerative) (sealed #t)
    (fields (mutable document) (mutable out-of-sync) (mutable diagnostics-pending)
            (mutable published-version) (mutable published-diagnostics)
            (mutable config) (mutable analysis) (mutable analysis-version) (mutable version-maps)
            (mutable contributions) (mutable analysable?)
            (mutable good-analysis) (mutable good-version) (mutable repaired-analysis) (mutable repaired-version)
            (mutable repaired-map)))

  (define document-entry-update!
    (case-lambda
      [(entry doc) (document-entry-update! entry doc '())]
      [(entry doc edits)
       (document-entry-document-set! entry doc)
       (document-entry-version-maps-set! entry
         (map (lambda (m) (cons (car m) (fold-left offset-map-add-edit (cdr m) edits)))
              (document-entry-version-maps entry)))]))

  (define (document-entry-retain-version! entry version)
    (unless (assv version (document-entry-version-maps entry))
      (document-entry-version-maps-set! entry
        (cons (cons version identity-offset-map) (document-entry-version-maps entry)))))

  (define (document-entry-version-map entry version)
    (cond [(assv version (document-entry-version-maps entry)) => cdr] [else #f]))

  (define (document-entry-analysis-map entry)
    (let ([version (document-entry-analysis-version entry)])
      (or (document-entry-version-map entry version)
          (and (eqv? version (document-version (document-entry-document entry))) identity-offset-map))))

  ;; Read-only features answer from the last analysis that has facts, mapped
  ;; through the edits since, so versions older than both it and the
  ;; installed analysis are no longer needed. An analysis of a repaired copy
  ;; serves completion and signature help only, until a newer good analysis
  ;; arrives.
  (define (document-entry-install-analysis! entry version analysis)
    (document-entry-analysis-set! entry analysis)
    (document-entry-analysis-version-set! entry version)
    (when (and (analysis? analysis) (analysis-facts analysis) (eq? (analysis-status analysis) 'complete))
      (document-entry-good-analysis-set! entry analysis)
      (document-entry-good-version-set! entry version)
      (when (and (document-entry-repaired-version entry) (<= (document-entry-repaired-version entry) version))
        (document-entry-repaired-analysis-set! entry #f)
        (document-entry-repaired-version-set! entry #f)))
    (drop-old-versions! entry))

  (define (document-entry-names-analysis entry)
    (or (document-entry-good-analysis entry) (document-entry-repaired-analysis entry)))

  (define (document-entry-install-repaired! entry version analysis copy-map)
    (when (or (not (document-entry-good-version entry)) (> version (document-entry-good-version entry)))
      (document-entry-repaired-analysis-set! entry analysis)
      (document-entry-repaired-version-set! entry version)
      (document-entry-repaired-map-set! entry copy-map)
      (drop-old-versions! entry)))

  (define (drop-old-versions! entry)
    (let ([oldest (apply min (filter values (list (document-entry-analysis-version entry)
                                                  (document-entry-good-version entry)
                                                  (document-entry-repaired-version entry))))])
      (document-entry-version-maps-set! entry
        (filter (lambda (m) (>= (car m) oldest)) (document-entry-version-maps entry)))))
  (define (document-entry-out-of-sync? entry) (document-entry-out-of-sync entry))
  (define (document-entry-mark-out-of-sync! entry) (document-entry-out-of-sync-set! entry #t))
  (define (document-entry-diagnostics-pending? entry) (document-entry-diagnostics-pending entry))
  (define (document-entry-diagnostics-scheduled! entry) (document-entry-diagnostics-pending-set! entry #t))
  (define (document-entry-diagnostics-finished! entry) (document-entry-diagnostics-pending-set! entry #f))

  (define (document-entry-published! entry version diagnostics)
    (document-entry-published-version-set! entry version)
    (document-entry-published-diagnostics-set! entry diagnostics))

  ;; Documents are keyed by canonical path, so a file opened through a
  ;; symbolic link and directly is one document; a URI that is not a file
  ;; is its own key.
  (define-record-type document-table
    (nongenerative) (sealed #t)
    (fields by-key key-of-uri (mutable generation))
    (protocol
      (lambda (new)
        (lambda () (new (make-hashtable string-hash string=?) (make-hashtable string-hash string=?) 0)))))

  (define (open-document! table uri path text version)
    (unless (document-table? table) (assertion-violationf 'open-document! "~s is not a document table" table))
    (unless (string? uri) (assertion-violationf 'open-document! "~s is not a URI" uri))
    (unless (or (not path) (string? path)) (assertion-violationf 'open-document! "~s is not a path" path))
    (unless (string? text) (assertion-violationf 'open-document! "~s is not a string" text))
    (unless (json-integer? version)
      (assertion-violationf 'open-document! "~s is not a version" version))
    (let* ([key (or path uri)]
           [previous (hashtable-ref (document-table-by-key table) key #f)]
           [generation (fx+ (document-table-generation table) 1)]
           [entry (make-document-entry (new-document uri path generation version (make-text text) #f #f) #f #f #f #f
                    #f #f #f '() '() #f #f #f #f #f #f)])
      (document-table-generation-set! table generation)
      (hashtable-set! (document-table-key-of-uri table) uri key)
      (hashtable-set! (document-table-by-key table) key entry)
      (values entry previous)))

  ;; A URI whose document was opened again under another URI no longer
  ;; names it: the other URI's buffer may hold different text, so a change
  ;; sent for the first must not be applied to it.
  (define (document-entry-for table uri)
    (let* ([key (hashtable-ref (document-table-key-of-uri table) uri #f)]
           [entry (and key (hashtable-ref (document-table-by-key table) key #f))])
      (and entry (string=? uri (document-uri (document-entry-document entry))) entry)))

  (define (close-document! table uri)
    (let ([entry (document-entry-for table uri)])
      (hashtable-delete! (document-table-key-of-uri table) uri)
      (when entry
        (hashtable-delete! (document-table-by-key table) (or (document-path (document-entry-document entry)) uri)))
      entry))

  (define (document-table-entries table)
    (vector->list (hashtable-values (document-table-by-key table))))

  (define-record-type snapshot
    (nongenerative) (sealed #t)
    (fields documents entries encoding capabilities macro-refusal index roots closed))

  ;; The maps carry each analysis's positions to the version the snapshot
  ;; holds; a request answers for that version even when it is answered
  ;; later. A closed file has no analysis, only the index's summary of the
  ;; same text, if any.
  (define-record-type snapshot-entry
    (nongenerative) (sealed #t)
    (fields document good-analysis good-map repaired-analysis repaired-map summary))

  (define (version-map-to-current entry version)
    (and version
         (or (document-entry-version-map entry version)
             (and (eqv? version (document-version (document-entry-document entry))) identity-offset-map))))

  (define (take-snapshot table encoding capabilities macro-refusal index roots)
    (let ([documents (make-hashtable string-hash string=?)] [entries (make-hashtable string-hash string=?)])
      (vector-for-each
        (lambda (entry)
          (let ([doc (document-entry-document entry)])
            (hashtable-set! documents (document-uri doc) doc)
            (hashtable-set! entries (document-uri doc)
              (make-snapshot-entry doc
                (document-entry-good-analysis entry) (version-map-to-current entry (document-entry-good-version entry))
                (document-entry-repaired-analysis entry)
                (let ([m (version-map-to-current entry (document-entry-repaired-version entry))])
                  (and m (offset-map-compose (document-entry-repaired-map entry) m)))
                #f))))
        (hashtable-values (document-table-by-key table)))
      (make-snapshot (hashtable-copy documents #f) (hashtable-copy entries #f) encoding capabilities macro-refusal
        index roots #f)))

  (define (snapshot-with-closed-document snap doc)
    (let ([s (index-view-summary (snapshot-index snap) (document-path doc))])
      (make-snapshot (snapshot-documents snap) (snapshot-entries snap) (snapshot-encoding snap) (snapshot-capabilities snap)
        (snapshot-macro-refusal snap) (snapshot-index snap) (snapshot-roots snap)
        (make-snapshot-entry doc #f #f #f #f
          (and s (eq? (file-summary-status s) 'complete) (string=? (file-summary-hash s) (text-hash (document-text doc))) s)))))

  (define (snapshot-document snap uri)
    (or (hashtable-ref (snapshot-documents snap) uri #f)
        (let ([e (snapshot-closed snap)])
          (and e (string=? (document-uri (snapshot-entry-document e)) uri) (snapshot-entry-document e)))))

  (define (snapshot-entry-for snap uri)
    (or (hashtable-ref (snapshot-entries snap) uri #f)
        (let ([e (snapshot-closed snap)])
          (and e (string=? (document-uri (snapshot-entry-document e)) uri) e))))

  (define (snapshot-open-documents snap)
    (vector->list (hashtable-values (snapshot-documents snap))))

  (define (snapshot-entries-list snap)
    (vector->list (hashtable-values (snapshot-entries snap)))))
