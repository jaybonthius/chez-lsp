(import (chezscheme))
(define (f) (let ([x 1]) x))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ e) #`((quote #,(let ([k 10]) (lambda (v) (+ v k)))) e)])))
(write (list (f) (m 1)))
