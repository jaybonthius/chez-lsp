(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([a (exact->inexact (/ (string-length (symbol->string (syntax->datum #'id))) 3))]
                     [b (if (eq? (syntax->datum #'id) 'x) a (exact->inexact (/ (string-length (symbol->string (syntax->datum #'id))) 3)))])
                #`(list id (let ([p (quote #,(cons a b))]) (eq? (car p) (cdr p)))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
