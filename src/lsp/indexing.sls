(library (lsp indexing)
  (export
    ;; the files of the workspace
    enumerate-workspace enumerate-directories
    indexed-file? indexed-file-path indexed-file-config indexed-file-layout
    ;; what changed on disk since a view was made
    find-index-changes index-changes-changed index-changes-created index-changes-deleted
    index-changes-directories)
  (import (chezscheme) (analysis config) (analysis project) (analysis posix) (analysis path)
          (lsp index) (lsp gitignore))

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

  ;; A directory's configuration is found apart from its project's layout,
  ;; which can mean reading every file of the project, so that a directory
  ;; the walk does not enter costs no layout.
  (define (make-finder roots)
    (let ([configs (make-hashtable string-hash string=?)] [entries (make-hashtable string-hash string=?)]
          [layouts (make-hashtable string-hash string=?)])
      (define (find-config dir)
        (or (hashtable-ref configs dir #f)
            (let* ([root (or (find (lambda (r) (path-relative-to dir r)) roots) dir)]
                   [config (guard (c [(config-error? c) (default-project-config root c)])
                             (find-project-config (string-append dir "/.") root))])
              (hashtable-set! configs dir config)
              config)))
      (define (find-entry dir)
        (or (hashtable-ref entries dir #f)
            (let* ([config (find-config dir)]
                   [layout (or (hashtable-ref layouts (config-root config) #f)
                               (let ([l (compute-project-layout config #f)])
                                 (hashtable-set! layouts (config-root config) l)
                                 l))]
                   [entry (cons config layout)])
              (hashtable-set! entries dir entry)
              entry)))
      (values find-config find-entry)))

  (define (repository? dir) (file-exists? (string-append dir "/.git")))

  ;; A repository nested in a project and not one of its submodules is a
  ;; project of its own, left to its own workspace: a folder that holds many
  ;; checkouts would otherwise be indexed as one project of all their files.
  (define (nested-repository? find-config dir p)
    (and (repository? p)
         (not (string=? (config-root (find-config dir)) (config-root (find-config p))))))

  ;; Outside a repository no .gitignore above the walk's start applies.
  (define (ignore-rules-above dir)
    (let loop ([d (path-parent dir)] [chain '()])
      (cond
        [(or (repository? dir) (string=? d "") (string=? d dir)) '()]
        [(repository? d) (apply append (map read-ignore-rules (cons d chain)))]
        [(string=? d "/") '()]
        [else (loop (path-parent d) (cons d chain))])))

  ;; A directory whose name starts with a dot holds tools' data or another
  ;; checkout's, such as .git and .akku, whose third-party libraries are
  ;; not the workspace's own. A link can lead out of the workspace, or back
  ;; into it for ever.
  (define (walk-directory dir rules find-config find enter? files directories)
    (let ([names (guard (c [(i/o-error? c) '()]) (directory-list dir))]
          [rules (append rules (read-ignore-rules dir))])
      (set-cdr! directories (cons (cons dir (stamp-list dir)) (cdr directories)))
      (for-each
        (lambda (name)
          (let ([p (string-append dir "/" name)])
            (cond
              [(char=? (string-ref name 0) #\.) (void)]
              [(file-symbolic-link? p) (void)]
              [(file-directory? p)
               (when (and (enter? p) (not (config-excluded? (find-config dir) p)) (not (ignored? rules p #t))
                          (not (nested-repository? find-config dir p)))
                 (walk-directory p (if (repository? p) '() rules) find-config find enter? files directories))]
              [else
               (let ([entry (find dir)])
                 (when (and (source-file? (car entry) p) (not (config-excluded? (car entry) p)) (not (ignored? rules p #f)))
                   (set-cdr! files (cons (make-indexed-file p (car entry) (cdr entry)) (cdr files)))))])))
        (list-sort string<? names))))

  ;; A directory's stamp tells later that a file was created or deleted in
  ;; it.
  (define (enumerate-workspace roots)
    (enumerate-directories roots roots #t))

  (define (enumerate-directories roots dirs recursive?)
    (walk-directories roots dirs (lambda (p) recursive?)))

  (define (walk-directories roots dirs enter?)
    (let-values ([(find-config find) (make-finder roots)])
      (let ([files (list 'files)] [directories (list 'directories)])
        (for-each (lambda (dir) (when (file-directory? dir) (walk-directory dir (ignore-rules-above dir) find-config find enter? files directories))) dirs)
        (values (reverse (cdr files)) (cdr directories)))))

  (define (find-index-changes roots view directories)
    ;; Most files of a project depend on the same few libraries, so each
    ;; path is looked at once per check.
    (let* ([seen-stamps (make-hashtable string-hash string=?)]
           [current-stamp (lambda (p)
                            (let ([known (hashtable-ref seen-stamps p 'unknown)])
                              (if (eq? known 'unknown)
                                  (let ([s (stamp-list p)]) (hashtable-set! seen-stamps p s) s)
                                  known)))]
           [summaries (map (lambda (p) (index-view-summary view p)) (index-view-files view))]
           [stale (filter (lambda (s)
                            (or (not (file-exists? (file-summary-path s)))
                                (exists (lambda (d) (and (dependency-stamp d) (not (equal? (current-stamp (dependency-path d)) (dependency-stamp d)))))
                                        (file-summary-dependencies s))))
                          summaries)]
           [moved (map car (filter (lambda (d) (not (equal? (stamp-list (car d)) (cdr d)))) directories))]
           [known (let ([t (make-hashtable string-hash string=?)])
                    (for-each (lambda (d) (hashtable-set! t (car d) #t)) directories)
                    t)])
      ;; Of the directories in one whose stamp moved, only those not listed
      ;; before are walked: each of the others has a stamp of its own, and
      ;; walking a large workspace again for a file created at its top
      ;; costs seconds.
      (let-values ([(files stamps) (walk-directories roots moved (lambda (p) (not (hashtable-contains? known p))))])
        (make-index-changes
          (let-values ([(find-config find) (make-finder roots)])
            (map (lambda (p) (let ([entry (find (path-parent p))]) (make-indexed-file p (car entry) (cdr entry))))
                 (filter file-exists? (map file-summary-path stale))))
          (filter (lambda (f) (not (index-view-summary view (indexed-file-path f)))) files)
          (filter (lambda (p) (not (file-exists? p))) (map file-summary-path stale))
          stamps)))))
