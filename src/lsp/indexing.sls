(library (lsp indexing)
  (export
    ;; the files of the workspace
    enumerate-workspace index-paths indexed-file? indexed-file-path indexed-file-config indexed-file-layout
    ;; what changed on disk since a view was made
    find-index-changes index-changes? index-changes-changed index-changes-created index-changes-deleted
    index-changes-layouts index-changes-projects)
  (import (chezscheme) (analysis config) (analysis project) (analysis posix) (analysis path)
          (lsp index))

  (define-record-type indexed-file
    (nongenerative) (sealed #t)
    (fields path config layout))

  ;; layouts are the layouts the changes were found with, projects the
  ;; roots of the projects the index covers.
  (define-record-type index-changes
    (nongenerative) (sealed #t)
    (fields changed created deleted layouts projects))

  (define (stamp-list p)
    (let ([s (path-stamp p)]) (and (file-stamp? s) (file-stamp->list s))))

  (define (source-file? config p)
    (member (string-append "." (or (path-extension p) "")) (config-source-extensions config)))

  (define (project-config path fallback-root)
    (guard (c [(config-error? c) (default-project-config fallback-root c)])
      (find-project-config path fallback-root)))

  ;; known maps a project's root to the layout it last had, which a layout
  ;; still current is, and from which a changed one is computed again
  ;; reading only the files that changed. Every layout used is added to it.
  (define (layout-for config known)
    (let* ([root (config-root config)] [previous (hashtable-ref known root #f)])
      (if (and previous (project-layout-current? previous) (config-current? (project-layout-config previous)))
          previous
          (let ([layout (compute-project-layout config previous)])
            (hashtable-set! known root layout)
            layout))))

  (define (layout-table layouts)
    (let ([known (make-hashtable string-hash string=?)])
      (for-each (lambda (layout) (hashtable-set! known (project-layout-root layout) layout)) layouts)
      known))

  ;; The index covers the project of each workspace folder and the projects
  ;; nested in it with a .cz of their own, which are developed in the same
  ;; checkout; a nested repository is another checkout, left out by the
  ;; projects' own rule of which paths belong to them.
  (define (enumerate-workspace roots layouts)
    (let ([known (layout-table layouts)] [seen (make-hashtable string-hash string=?)] [files '()])
      (define (enumerate! root config)
        (unless (hashtable-contains? seen (config-root config))
          (hashtable-set! seen (config-root config) #t)
          (let* ([layout (layout-for config known)] [config (project-layout-config layout)])
            (for-each
              (lambda (p) (when (path-relative-to p root) (set! files (cons (make-indexed-file p config layout) files))))
              (project-layout-source-files layout))
            (for-each
              (lambda (nested) (when (path-relative-to nested root) (enumerate! root (project-config (string-append nested "/.") nested))))
              (project-layout-projects layout)))))
      (for-each (lambda (root) (when (file-directory? root) (enumerate! root (project-config (string-append root "/.") root)))) roots)
      (values (reverse files)
              (filter (lambda (layout) (hashtable-contains? seen (project-layout-root layout)))
                      (vector->list (hashtable-values known)))
              (vector->list (hashtable-keys seen)))))

  ;; A path a client reports or saves is checked by the walk's own rule:
  ;; clients report files in ignored directories and nested checkouts too.
  (define (index-paths roots projects view layouts paths)
    (let ([known (layout-table layouts)])
      (let loop ([paths paths] [changed '()] [deleted '()])
        (if (null? paths)
            (make-index-changes (reverse changed) '() (reverse deleted) (vector->list (hashtable-values known)) projects)
            (let* ([p (car paths)]
                   [root (find (lambda (r) (path-relative-to p r)) roots)]
                   [config (and root (file-regular? p) (project-config p root))])
              (cond
                [(and config (member (config-root config) projects) (source-file? config p) (project-includes? config p))
                 (let ([layout (layout-for config known)])
                   (loop (cdr paths) (cons (make-indexed-file p (project-layout-config layout) layout) changed) deleted))]
                [(index-view-summary view p) (loop (cdr paths) changed (cons p deleted))]
                [else (loop (cdr paths) changed deleted)]))))))

  ;; An include is summarised by its includer, whatever project it is in,
  ;; so it leaves the index only when it is deleted.
  (define (find-index-changes roots view layouts)
    (let-values ([(files used projects) (enumerate-workspace roots layouts)])
      (let ([listed (make-hashtable string-hash string=?)] [stamps (make-hashtable string-hash string=?)])
        ;; Most files of a project depend on the same few libraries, so each
        ;; path is looked at once per check.
        (define (current-stamp p)
          (let ([known (hashtable-ref stamps p 'unknown)])
            (if (eq? known 'unknown)
                (let ([s (stamp-list p)]) (hashtable-set! stamps p s) s)
                known)))
        (define (stale? s)
          (exists (lambda (d) (and (dependency-stamp d) (not (equal? (current-stamp (dependency-path d)) (dependency-stamp d)))))
                  (file-summary-dependencies s)))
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
          used
          projects)))))
