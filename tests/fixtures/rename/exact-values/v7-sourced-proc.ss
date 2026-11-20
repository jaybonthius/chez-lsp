(import (chezscheme))
(define name #f)
(define-syntax note
  (lambda (s)
    (syntax-case s ()
      [(_ id) (set! name (syntax->datum #'id)) #'id])))
(define-syntax twice
  (syntax-rules ()
    [(_ k body) (vector (let-syntax ([k (identifier-syntax 'a)]) body)
                        (let-syntax ([k (identifier-syntax 'b)]) body))]))
(define (f) (let ([x 1]) (note x)))
(define-syntax m
  (let ([ps (twice k (lambda () k))])
    (lambda (s) #`((quote #,(vector-ref ps (if (eq? name 'x) 0 1)))))))
(write (list (f) (m)))
