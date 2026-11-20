(library (lib m)
  (export pick)
  (import (chezscheme))
  (define-syntax pick
    (lambda (s)
      (let ([tag 'slow])
        (syntax-case s (fast)
          [(_ fast e) #'(cons 'fast e)]
          [(_ other e) #`(cons '#,(datum->syntax #'other tag) e)])))))
