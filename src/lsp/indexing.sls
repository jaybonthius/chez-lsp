(library (lsp indexing)
  (export
    ;; the files of the workspace
    enumerate-workspace enumerate-directories
    indexed-file? indexed-file-path indexed-file-config indexed-file-layout
    ;; what changed on disk since a view was made
    find-index-changes index-changes-changed index-changes-created index-changes-deleted
    index-changes-directories)
  (import (chezscheme) (analysis config) (analysis project) (analysis posix) (analysis path)
          (lsp index))

  (define-record-type indexed-file
    (nongenerative) (sealed #t)
    (fields path config layout))

  (define-record-type index-changes
    (nongenerative) (sealed #t)
    (fields changed created deleted directories))

  (define (source-file? config p)
    (member (string-append "." (or (path-extension p) "")) (config-source-extensions config)))

  (define (stamp-list p)
    (let ([s (path-stamp p)]) (and (file-stamp? s) (file-stamp->list s))))

  ;; A directory whose name starts with a dot holds tools' data or another
  ;; checkout's, such as .git and .akku, whose third-party libraries are
  ;; not the workspace's own.
  (define (make-finder roots)
    (let ([configs (make-hashtable string-hash string=?)] [layouts (make-hashtable string-hash string=?)])
      (lambda (dir)
        (or (hashtable-ref configs dir #f)
            (let* ([root (or (find (lambda (r) (path-relative-to dir r)) roots) dir)]
                   [config (guard (c [(config-error? c) (default-project-config root c)])
                             (find-project-config (string-append dir "/.") root))]
                   [layout (or (hashtable-ref layouts (config-root config) #f)
                               (let ([l (compute-project-layout config #f)])
                                 (hashtable-set! layouts (config-root config) l)
                                 l))]
                   [entry (cons config layout)])
              (hashtable-set! configs dir entry)
              entry)))))

  (define (walk-directory dir find recursive? files directories)
    (let ([names (guard (c [(i/o-error? c) '()]) (directory-list dir))])
      (set-cdr! directories (cons (cons dir (stamp-list dir)) (cdr directories)))
      (for-each
        (lambda (name)
          (let ([p (string-append dir "/" name)])
            (cond
              [(char=? (string-ref name 0) #\.) (void)]
              [(file-directory? p)
               (when (and recursive? (not (config-excluded? (car (find dir)) p)))
                 (walk-directory p find #t files directories))]
              [else
               (let ([entry (find dir)])
                 (when (and (source-file? (car entry) p) (not (config-excluded? (car entry) p)))
                   (set-cdr! files (cons (make-indexed-file p (car entry) (cdr entry)) (cdr files)))))])))
        (list-sort string<? names))))

  ;; A directory's stamp tells later that a file was created or deleted in
  ;; it.
  (define (enumerate-workspace roots)
    (enumerate-directories roots roots #t))

  (define (enumerate-directories roots dirs recursive?)
    (let ([find (make-finder roots)] [files (list 'files)] [directories (list 'directories)])
      (for-each (lambda (dir) (when (file-directory? dir) (walk-directory dir find recursive? files directories))) dirs)
      (values (reverse (cdr files)) (cdr directories))))

  (define (find-index-changes roots view directories)
    (let* ([summaries (map (lambda (p) (index-view-summary view p)) (index-view-files view))]
           [stale (filter (lambda (s)
                            (or (not (file-exists? (file-summary-path s)))
                                (exists (lambda (d) (and (dependency-stamp d) (not (equal? (stamp-list (dependency-path d)) (dependency-stamp d)))))
                                        (file-summary-dependencies s))))
                          summaries)]
           [moved (map car (filter (lambda (d) (not (equal? (stamp-list (car d)) (cdr d)))) directories))])
      (let-values ([(files stamps) (enumerate-directories roots moved #t)])
        (make-index-changes
          (let ([find (make-finder roots)])
            (map (lambda (p) (let ([entry (find (path-parent p))]) (make-indexed-file p (car entry) (cdr entry))))
                 (filter file-exists? (map file-summary-path stale))))
          (filter (lambda (f) (not (index-view-summary view (indexed-file-path f)))) files)
          (filter (lambda (p) (not (file-exists? p))) (map file-summary-path stale))
          stamps)))))
