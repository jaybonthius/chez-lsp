(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([rtd (make-record-type-descriptor 'cell #f #f #f #f '#((immutable v)))]
                     [l (list 1 2)])
                (set-cdr! (cdr l) l)
                #`(list id (record? (quote #,((record-constructor (make-record-constructor-descriptor rtd #f #f)) (datum->syntax #'id l))))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
