(import (chezscheme))
(define e 5)
(define-syntax twice
  (syntax-rules ()
    [(_ e) (list e e)]))
(define-syntax tag
  (lambda (s)
    (syntax-case s (fast)
      [(_ fast v) #'(cons 'fast v)]
      [(_ other v) #'(cons 'slow v)])))
(define (g lst)
  (let ([n (length lst)])
    (cond
      [(assv n '((1 . one) (2 . two))) => cdr]
      [(zero? n) (tag fast n)]
      [else (twice n)])))
(display (list e (g '()) (g '(a)) (g '(a b c))))
