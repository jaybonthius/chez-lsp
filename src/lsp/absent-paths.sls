(library (lsp absent-paths)
  (export make-absent-paths absent-paths? absent-paths-add! absent-paths-count absent-paths-appeared?)
  (import (chezscheme) (analysis posix))

  ;; The set belongs to one thread at a time.
  (define-record-type (absent-paths new-absent-paths absent-paths?)
    (nongenerative) (sealed #t)
    (fields directories)
    (protocol (lambda (new) (lambda () (new (make-hashtable string-hash string=?))))))

  (define (make-absent-paths) (new-absent-paths))

  (define (check-set who a)
    (unless (absent-paths? a) (assertion-violationf who "~s is not a set of absent paths" a)))

  (define (absent-paths-add! a paths)
    (check-set 'absent-paths-add! a)
    (unless (and (list? paths) (for-all string? paths))
      (assertion-violationf 'absent-paths-add! "~s is not a list of paths" paths))
    (for-each
      (lambda (p)
        (let* ([directory (path-parent p)]
               [names (or (hashtable-ref (absent-paths-directories a) directory #f)
                          (let ([names (make-hashtable string-hash string=?)])
                            (hashtable-set! (absent-paths-directories a) directory names)
                            names))])
          (hashtable-set! names (path-last p) #t)))
      paths))

  (define (absent-paths-count a)
    (check-set 'absent-paths-count a)
    (fold-left (lambda (n names) (fx+ n (hashtable-size names))) 0
      (vector->list (hashtable-values (absent-paths-directories a)))))

  ;; A library directory is searched for every library a project imports,
  ;; so listing each directory costs far less than looking at each path.
  ;; Only a listed name needs a look, which tells a link to nothing from a
  ;; file. A directory that exists and cannot be listed can still hold
  ;; files that can be opened.
  (define (absent-paths-appeared? a)
    (check-set 'absent-paths-appeared? a)
    (let-values ([(directories names) (hashtable-entries (absent-paths-directories a))])
      (let loop ([i 0])
        (and (fx< i (vector-length directories))
             (or (appeared-in? (vector-ref directories i) (vector-ref names i))
                 (loop (fx+ i 1)))))))

  (define (appeared-in? directory names)
    (define (present? name) (and (path-stamp (path-build directory name)) #t))
    (let ([entries (guard (c [(i/o-error? c) #f]) (directory-list directory))])
      (cond
        [entries (exists (lambda (name) (and (hashtable-contains? names name) (present? name))) entries)]
        [(path-stamp directory) (exists present? (vector->list (hashtable-keys names)))]
        [else #f]))))
