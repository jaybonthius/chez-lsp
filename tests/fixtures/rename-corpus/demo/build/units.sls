(library (demo build units)
  (export build-units! core-contracts-directory)
  (import (chezscheme) (demo core contracts))

  (define core-contracts-directory (make-parameter "contracts"))

  (define (object-file source)
    (let ([object (string-append (path-root source) ".so")])
      (unless (and (file-exists? object) (>= (file-modification-time object) (file-modification-time source)))
        (compile-library source object))
      object))

  (define (unit-sources directory)
    (map (lambda (f) (string-append directory "/" f))
      (filter (lambda (name) (equal? (path-extension name) "sls")) (directory-list directory))))

  (define (contract-homes names)
    (let ([tables (make-eq-hashtable)])
      (for-each
        (lambda (name) (hashtable-update! tables (contract-declaration-home name) (lambda (l) (cons name l)) '()))
        names)
      tables))

  (define (unit-name source)
    (let ([n (path-last (path-root source))])
      (string->symbol n)))

  (define (build-units! directory)
    (let* ([sources (unit-sources directory)]
           [objects (map object-file sources)])
      (printf "built ~a units in ~a~%" (length objects) directory)
      (map cons (map unit-name sources) objects))))
