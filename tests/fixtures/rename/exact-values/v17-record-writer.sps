(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([rtd (make-record-type-descriptor 'cell #f #f #f #f '#((immutable v)))]
                     [name (syntax->datum #'id)])
                (record-writer rtd (lambda (r p wr) (display name p)))
                #`(list id (format "~a" (quote #,((record-constructor (make-record-constructor-descriptor rtd #f #f)) 0)))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
