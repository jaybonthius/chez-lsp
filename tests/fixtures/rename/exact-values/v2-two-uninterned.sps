(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([u (string->uninterned-symbol "tag")]
                     [v (if (eq? (syntax->datum #'id) 'x) u (string->uninterned-symbol "tag"))])
                #`(list id (eq? (quote #,(datum->syntax #'id u)) (quote #,(datum->syntax #'id v)))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
