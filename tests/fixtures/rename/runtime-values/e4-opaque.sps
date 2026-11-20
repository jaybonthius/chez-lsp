(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([rtd (make-record-type-descriptor 'cell #f #f #f #t '#((immutable v)))]
                     [obj ((record-constructor (make-record-constructor-descriptor rtd #f #f)) (syntax->datum #'id))])
                #`(list id ((record-accessor (quote #,rtd) 0) (quote #,obj))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
