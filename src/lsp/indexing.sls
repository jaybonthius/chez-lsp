(library (lsp indexing)
  (export
    ;; the layouts one task works from
    make-layout-cache cached-layout layout-cache-computed
    ;; the files of the workspace
    enumerate-workspace index-paths indexed-file? indexed-file-path indexed-file-config indexed-file-layout
    ;; what changed on disk since a view was made
    find-index-changes index-changes? index-changes-changed index-changes-created index-changes-deleted
    index-changes-layouts index-changes-projects index-changes-stamps)
  (import (chezscheme) (analysis config) (analysis project) (analysis posix) (analysis path)
          (lsp index))

  (define-record-type indexed-file
    (nongenerative) (sealed #t)
    (fields path config layout))

  (define-record-type index-changes
    (nongenerative) (sealed #t)
    (fields changed created deleted layouts projects stamps))

  (define (stamp-list p)
    (let ([s (path-stamp p)]) (and (file-stamp? s) (file-stamp->list s))))

  (define (source-file? config p)
    (member (string-append "." (or (path-extension p) "")) (config-source-extensions config)))

  (define (project-config path fallback-root)
    (guard (c [(config-error? c) (default-project-config fallback-root c)])
      (find-project-config path fallback-root)))

  ;; Checking a layout's stamps costs a stat for each of its files and
  ;; directories, so a task checks each root's layout once. The owner
  ;; installs a layout the task computed only if it still holds the one it
  ;; replaced, since another task may have installed a newer one meanwhile.
  (define-record-type layout-cache
    (nongenerative) (sealed #t)
    (fields table checked other-directories (mutable computed))
    (protocol
      (lambda (new)
        (lambda (layouts other-directories)
          (let ([table (make-hashtable string-hash string=?)])
            (for-each (lambda (layout) (hashtable-set! table (project-layout-root layout) layout)) layouts)
            (new table (make-hashtable string-hash string=?) other-directories '()))))))

  (define (cached-layout cache config)
    (unless (layout-cache? cache) (assertion-violationf 'cached-layout "~s is not a layout cache" cache))
    (let* ([root (config-root config)] [previous (hashtable-ref (layout-cache-table cache) root #f)])
      (if (and previous
               (or (hashtable-contains? (layout-cache-checked cache) root)
                   (and (project-layout-current? previous (layout-cache-other-directories cache)) (config-current? (project-layout-config previous)))))
          (begin (hashtable-set! (layout-cache-checked cache) root #t) previous)
          (let ([layout (compute-project-layout config previous (layout-cache-other-directories cache))])
            (hashtable-set! (layout-cache-table cache) root layout)
            (hashtable-set! (layout-cache-checked cache) root #t)
            (layout-cache-computed-set! cache (cons (cons layout previous) (layout-cache-computed cache)))
            layout))))

  (define (in-index-order files) (after-imports files indexed-file-path indexed-file-layout))

  ;; The index covers the project of each workspace folder and the projects
  ;; nested in it with a .cz of their own, which are developed in the same
  ;; checkout; a nested repository is another checkout, left out by the
  ;; projects' own rule of which paths belong to them.
  (define (enumerate-workspace roots cache)
    (let ([seen (make-hashtable string-hash string=?)] [files '()])
      (define (enumerate! root config)
        (unless (hashtable-contains? seen (config-root config))
          (hashtable-set! seen (config-root config) #t)
          (let* ([layout (cached-layout cache config)] [config (project-layout-config layout)])
            (for-each
              (lambda (p) (when (path-relative-to p root) (set! files (cons (make-indexed-file p config layout) files))))
              (project-layout-source-files layout))
            (for-each
              (lambda (nested) (when (path-relative-to nested root) (enumerate! root (project-config (string-append nested "/.") nested))))
              (project-layout-projects layout)))))
      (for-each (lambda (root) (when (file-directory? root) (enumerate! root (project-config (string-append root "/.") root)))) roots)
      (make-index-changes '() (in-index-order (reverse files)) '() (layout-cache-computed cache) (vector->list (hashtable-keys seen))
        (make-hashtable string-hash string=?))))

  ;; A path a client reports or saves is checked by the walk's own rule:
  ;; clients report files in ignored directories and nested checkouts too.
  ;; An include summary stays while its file exists, as in a poll. The files
  ;; that read a changed one, directly or through others, are found here at
  ;; once and each is taken once, since files can read each other: an include
  ;; shares its includer's dependencies, and imports can form a cycle.
  (define (index-paths roots projects view cache paths)
    (let ([readers-of (readers-by-dependency view)] [taken (make-hashtable string-hash string=?)])
      (let loop ([paths paths] [changed '()] [deleted '()])
        (cond
          [(null? paths)
           (make-index-changes (in-index-order (reverse changed)) '() (reverse deleted) (layout-cache-computed cache) projects
             (make-hashtable string-hash string=?))]
          [(hashtable-contains? taken (car paths)) (loop (cdr paths) changed deleted)]
          [else
           (let* ([p (car paths)]
                  [root (find (lambda (r) (path-relative-to p r)) roots)]
                  [config (and root (file-regular? p) (project-config p root))]
                  [summary (index-view-summary view p)]
                  [with-readers (lambda () (append (cdr paths) (hashtable-ref readers-of p '())))])
             (hashtable-set! taken p #t)
             (cond
               [(and config (member (config-root config) projects) (source-file? config p) (project-includes? config p))
                (let ([layout (cached-layout cache config)])
                  (loop (with-readers) (cons (make-indexed-file p (project-layout-config layout) layout) changed) deleted))]
               [(and summary (eq? (file-summary-kind summary) 'include) (file-exists? p)) (loop (cdr paths) changed deleted)]
               [summary (loop (with-readers) changed (cons p deleted))]
               [else (loop (cdr paths) changed deleted)]))]))))

  (define (readers-by-dependency view)
    (let ([readers-of (make-hashtable string-hash string=?)])
      (for-each
        (lambda (p)
          (for-each
            (lambda (d) (hashtable-update! readers-of (dependency-path d) (lambda (readers) (cons p readers)) '()))
            (file-summary-dependencies (index-view-summary view p))))
        (list-sort string>? (index-view-files view)))
      readers-of))

  ;; An include is summarised by its includer, whatever project it is in,
  ;; so it leaves the index only when it is deleted, and its summary holds
  ;; the dependencies of whichever includer was indexed last, which may no
  ;; longer include it. While a file waits to be indexed its summary stays
  ;; out of date, so it is found changed again only for a change that the
  ;; last check, which saw the stamps in seen, did not see.
  (define (find-index-changes roots view cache seen)
    (let* ([listing (enumerate-workspace roots cache)] [files (index-changes-created listing)])
      (let ([listed (make-hashtable string-hash string=?)] [stamps (make-hashtable string-hash string=?)])
        ;; Most files of a project depend on the same few libraries, so each
        ;; path is looked at once per check.
        (define (current-stamp p)
          (let ([known (hashtable-ref stamps p 'unknown)])
            (if (eq? known 'unknown)
                (let ([s (stamp-list p)]) (hashtable-set! stamps p s) s)
                known)))
        (define included
          (let ([t (make-hashtable string-hash string=?)])
            (for-each
              (lambda (p) (for-each (lambda (i) (hashtable-set! t i #t)) (file-summary-includes (index-view-summary view p))))
              (index-view-files view))
            t))
        (define (own-dependencies s)
          (let ([p (file-summary-path s)])
            (if (and (eq? (file-summary-kind s) 'include) (hashtable-contains? included p))
                (filter (lambda (d) (string=? (dependency-path d) p)) (file-summary-dependencies s))
                (file-summary-dependencies s))))
        ;; Every dependency is looked at, past the first that changed, so
        ;; that the next check knows the stamps of all.
        (define (stale? s)
          (let ([waiting? (index-view-expects? view (file-summary-path s))])
            (pair?
              (filter
                (lambda (d)
                  (and (dependency-stamp d)
                       (let ([now (current-stamp (dependency-path d))])
                         (and (not (equal? now (dependency-stamp d)))
                              (not (and waiting? (equal? now (hashtable-ref seen (dependency-path d) 'unseen))))))))
                (own-dependencies s)))))
        (for-each (lambda (f) (hashtable-set! listed (indexed-file-path f) #t)) files)
        (make-index-changes
          (filter (lambda (f) (let ([s (index-view-summary view (indexed-file-path f))]) (and s (stale? s)))) files)
          (filter (lambda (f) (let ([p (indexed-file-path f)]) (not (or (index-view-summary view p) (index-view-expects? view p)))))
                  files)
          (filter (lambda (p)
                    (let ([s (index-view-summary view p)])
                      (if (eq? (file-summary-kind s) 'include)
                          (not (file-exists? p))
                          (not (hashtable-contains? listed p)))))
                  (index-view-files view))
          (index-changes-layouts listing)
          (index-changes-projects listing)
          stamps)))))
