(library (lsp docs)
  (export
    ;; documented bindings
    documented-libraries documentation-for
    documentation? documentation-library documentation-name documentation-category
    documentation-forms documentation-text documentation-csug-url documentation-tspl-url
    documentation-signatures
    ;; the parameters a documented form names
    form-signature? form-signature-form form-signature-head form-signature-parameters form-signature-rest?)
  (import (chezscheme) (lsp docs-data))

  (define-record-type documentation
    (nongenerative) (sealed #t)
    (fields library name category forms text csug-url tspl-url signatures))

  (define-record-type form-signature
    (nongenerative) (sealed #t)
    (fields form head parameters rest?))

  (define (documented-libraries) (map car documentation-data))

  (define tables
    (map (lambda (entry)
           (let ([table (make-hashtable string-hash string=?)])
             (vector-for-each
               (lambda (v)
                 (hashtable-set! table (vector-ref v 0)
                   (make-documentation (car entry) (vector-ref v 0) (vector-ref v 1) (vector->list (vector-ref v 2))
                     (vector-ref v 3) (vector-ref v 4) (vector-ref v 5)
                     (filter values
                       (map (lambda (form p)
                              (and p (make-form-signature form (vector-ref p 0) (vector->list (vector-ref p 2)) (vector-ref p 1))))
                            (vector->list (vector-ref v 2)) (vector->list (vector-ref v 6)))))))
               (cdr entry))
             (cons (car entry) table)))
         documentation-data))

  ;; Keyed by the binding, not the name: (rnrs) and (chezscheme) bind case
  ;; and syntax-rules to different keywords.
  (define (documentation-for library name)
    (unless (and (list? library) (andmap symbol? library))
      (assertion-violationf 'documentation-for "~s is not a library name" library))
    (unless (string? name) (assertion-violationf 'documentation-for "~s is not a string" name))
    (let ([table (assoc library tables)])
      (and table (hashtable-ref (cdr table) name #f)))))
