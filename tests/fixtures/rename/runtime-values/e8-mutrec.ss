(import (chezscheme))
(define-syntax bx
  (let* ([rtd (make-record-type-descriptor 'cell #f #f #f #f '#((mutable v)))]
         [the-cell ((record-constructor (make-record-constructor-descriptor rtd #f #f)) "init")])
    (lambda (s)
      (syntax-case s ()
        [(_) #`(quote #,the-cell)]
        [(_ id) (begin ((record-mutator rtd 0) the-cell (symbol->string (syntax->datum #'id))) #'id)]))))
(define b (bx))
(define (f) (let ([x 1]) (bx x)))
(write (list (f) ((record-accessor (record-rtd b) 0) b)))
