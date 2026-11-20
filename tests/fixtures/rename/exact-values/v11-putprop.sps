(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (begin (putprop 'tag 'k (syntax->datum #'id)) #'(list id (getprop 'tag 'k)))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
