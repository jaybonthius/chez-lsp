(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let* ([l (list 1 2)] [stx (datum->syntax #'id l)])
                (set-car! l stx)
                #`(list id (identifier? (quote #,stx))))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
