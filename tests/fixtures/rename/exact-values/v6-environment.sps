(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let ([e (copy-environment (scheme-environment) #t '())])
                (define-top-level-value 'v (syntax->datum #'id) e)
                #`(list id (top-level-value 'v (quote #,e))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
