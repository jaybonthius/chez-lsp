(import (chezscheme))
(define-syntax pick
  (lambda (s)
    (define (build e tag) (with-syntax ([e e] [tag tag]) #'(cons 'tag e)))
    (syntax-case s (fast)
      [(_ fast e) (build #'e #'fast)]
      [(_ other e) (build #'e #'slow)])))
(define (f) (let ([x 1]) (pick fast x)))
(display (f))
