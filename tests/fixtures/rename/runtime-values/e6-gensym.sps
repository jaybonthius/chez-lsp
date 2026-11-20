(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) #`(list id (symbol->string (quote #,(datum->syntax #'id (gensym (symbol->string (syntax->datum #'id)))))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
