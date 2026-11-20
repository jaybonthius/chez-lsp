(import (chezscheme))
(define top 'T)
(alias a top)
(alias b top)
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(k p)
       (let ([ma (free-identifier=? #'p (datum->syntax #'k 'a))]
             [mb (free-identifier=? #'p (datum->syntax #'k 'b))])
         (cond [ma #'(list p 'via-a)] [mb #'(list p 'via-b)] [else #'(list p 'none)]))])))
(define (f) (let ([a 1]) (m a)))
(display (f))
