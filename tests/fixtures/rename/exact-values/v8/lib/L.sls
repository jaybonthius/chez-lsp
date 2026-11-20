(library (L) (export bx the-cell-value) (import (chezscheme))
  (define-syntax bx
    (let* ([rtd (make-record-type-descriptor 'cell #f #f #f #f '#((mutable v)))]
           [c ((record-constructor (make-record-constructor-descriptor rtd #f #f)) "init")])
      (lambda (s)
        (syntax-case s ()
          [(_) #`(quote #,c)]
          [(_ id) (begin ((record-mutator rtd 0) c (symbol->string (syntax->datum #'id))) #'id)]))))
  (define b (bx))
  (define (the-cell-value) ((record-accessor (record-rtd b) 0) b)))
