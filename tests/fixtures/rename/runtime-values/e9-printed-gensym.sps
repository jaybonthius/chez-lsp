(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) #`(list id #,(format "#{~a q}" (syntax->datum #'id)))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
