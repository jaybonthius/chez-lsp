(import (chezscheme))
(define-syntax try-def
  (lambda (x)
    (guard (c [#t #f]) (expand '(define-syntax)))
    #'(define tried 1)))
(define-syntax mk-mod2
  (lambda (x)
    (syntax-case x ()
      [(k body) (with-syntax ([n (datum->syntax #'k 'gmod2)]) #'(module n () body))])))
(define-syntax mk-outer
  (lambda (x)
    (syntax-case x ()
      [(k body) (with-syntax ([n (datum->syntax #'k 'gouter)]) #'(module n () body))])))
(mk-outer (mk-mod2 (try-def)))
(define-syntax mk-kw2
  (lambda (x)
    (syntax-case x ()
      [(k) (with-syntax ([n (datum->syntax #'k 'gkw2)]) #'(define-syntax n (lambda (y) #'1)))])))
(mk-kw2)
