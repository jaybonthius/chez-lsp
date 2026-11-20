(import (chezscheme))
(define-ftype cell (struct [v int]))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) #`(list id (ftype-pointer? (quote #,(make-ftype-pointer cell (if (eq? (syntax->datum #'id) 'x) 0 8)))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
