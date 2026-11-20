(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) #`(list id #,(if (eq? (syntax->datum #'id) 'x) "line 1, char 23 of v12-loc-alias.sps" "line 2, char 1 of v12-loc-alias.sps"))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
