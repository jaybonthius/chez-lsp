;; Chez hands a library it finds as source to the compile handler, which
;; installs it and writes nothing, so every library loads from source and
;; one in a language can be read by its language. The object file is given
;; as /dev/null because Chez makes the directories above it. The handler
;; Chez had still serves project code that compiles a library to an object
;; file of its own.
;; A library that two roots of the project supply is reported as not found,
;; without searching, so Chez never picks one of them by the order of the
;; directories.
(define (with-dependency-loading settings note-library! note-absent! note-missing! thunk)
  (define sources (make-hashtable string-hash string=?))
  (parameterize ([library-directories
                  (map (lambda (d) (cons d no-object)) (worker-settings-library-directories settings))]
                 [library-extensions (worker-settings-library-extensions settings)]
                 [compile-imported-libraries #t]
                 [compile-library-handler
                  (let ([previous (compile-library-handler)])
                    (lambda (src obj)
                      (if (string=? obj no-object)
                          (install-library! src (hashtable-ref sources src src))
                          (previous src obj))))]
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
                            (cond
                              [(not src) (values src obj obj-exists?)]
                              [(overlay-for src)
                               => (lambda (o)
                                    (let ([copy (overlay-copy! o)])
                                      (hashtable-set! sources copy src)
                                      (values copy no-object #f)))]
                              [else (values src no-object #f)])))))])
    (thunk)))

(define no-object "/dev/null")

;; found is where the search found the library, which src is a copy of when
;; it is an overlay's, and which names a library in a language. The path is
;; made absolute because load-library searches for a relative one.
(define (install-library! src found)
  (let* ([bytes (read-file-bytes src)] [text (decode-source-bytes bytes)])
    (if (language-line-end text)
        (let-values ([(name directory)
                      (language-library-name+directory (absolute-source-path found)
                        (map (lambda (d) (absolute-source-path (car d))) (library-directories))
                        (map car (library-extensions)))])
          (eval
            (parameterize ([loading-libraries (cons name (loading-libraries))])
              (language-library-form
                (read-language-file text (make-source-file-descriptor src (open-bytevector-input-port bytes)))
                (map string->symbol name)))))
        (load-library (absolute-source-path src)))))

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
