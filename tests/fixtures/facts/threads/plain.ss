(define-syntax m
  (lambda (x)
    (syntax-case x ()
      [(_ id other) (begin (void) #'(define id 2))])))
(m y f)
(define (f) y)
