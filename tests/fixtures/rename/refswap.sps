(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(k) (with-syntax ([a (datum->syntax #'k 'car)] [b (datum->syntax #'k 'cdr)])
             #'(list (a '(1 . 2)) (b '(1 . 2))))])))
(define (f) (let ([car (lambda (p) 'local)]) (m)))
(write (f))
