;; Each library directory is paired with /dev/null as its object directory,
;; under which no object file can exist, so every library loads from source.
;; A library that two roots of the project supply is reported as not found,
;; without searching, so Chez never picks one of them by the order of the
;; directories.
(define (with-dependency-loading settings note-library! note-absent! note-missing! thunk)
  (parameterize ([library-directories
                  (map (lambda (d) (cons d "/dev/null")) (worker-settings-library-directories settings))]
                 [library-extensions (worker-settings-library-extensions settings)]
                 [compile-imported-libraries #f]
                 [library-search-handler
                  (let ([previous (library-search-handler)])
                    (lambda (who name dir* ext*)
                      (if (member name (worker-settings-ambiguous-libraries settings))
                          (begin
                            (note-missing! name)
                            (values #f #f #f))
                          (let-values ([(src obj obj-exists?) (previous who name dir* ext*)])
                            (for-each note-absent! (searched-candidates name dir* ext* src))
                            (if src (note-library! src name) (note-missing! name))
                            (let ([o (overlay-for src)])
                              (if o
                                  (values (overlay-copy! o) obj #f)
                                  (values src obj obj-exists?)))))))])
    (thunk)))

;; The library search Chez documents, repeated to learn every candidate it
;; tried before the one it used, so that a file created at one of them later
;; is seen to shadow the one this run loaded.
(define (searched-candidates path dir* ext* found)
  (let ([rpath (fold-left (lambda (dir elem) (string-append dir "/" (symbol->string elem)))
                 (symbol->string (car path)) (cdr path))])
    (let loop ([dirs dir*] [acc '()])
      (if (null? dirs)
          (reverse acc)
          (let ext-loop ([exts ext*] [acc acc])
            (if (null? exts)
                (loop (cdr dirs) acc)
                (let ([candidate (let ([dir (caar dirs)])
                                   (if (string=? dir ".")
                                       (string-append rpath (caar exts))
                                       (string-append dir "/" rpath (caar exts))))])
                  (if (and found (string=? candidate found))
                      (reverse acc)
                      (ext-loop (cdr exts) (cons candidate acc))))))))))

;; Akku installs a project's library as a link to its file, so the search
;; finds the link where the document has the file's own path.
(define (shadows-another-file? path form)
  (let ([name (library-form-library-name form)])
    (and name
         (let-values ([(src obj obj-exists?)
                       (default-library-search-handler 'import name (library-directories) (library-extensions))])
           (not (and src (equal? (resolved-path src) (resolved-path path))))))))

(define (resolved-path p)
  (or (guard (c [(posix-error? c) #f]) (real-path p)) p))
