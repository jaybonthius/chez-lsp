(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([a (expt 10 30)]
                     [b (if (eq? (syntax->datum #'id) 'x) a (expt 10 30))])
                #`(list id (let ([p (quote #,(cons a b))]) (eq? (car p) (cdr p)))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
