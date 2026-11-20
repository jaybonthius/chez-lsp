(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) #`(list id (eq? (quote #,(datum->syntax #'id (if (eq? (syntax->datum #'id) 'x) 'tag (string->uninterned-symbol "tag")))) 'tag))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
