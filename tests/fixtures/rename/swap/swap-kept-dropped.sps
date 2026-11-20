(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(k)
       (let ([out (datum->syntax #'here 'a)])
         (let ([ra (free-identifier=? (datum->syntax #'k 'a) out)]
               [rb (free-identifier=? (datum->syntax #'k 'b) out)])
           (if ra #''same-a (if rb #''same-b #''differ))))])))
(define (f) (let ([a 1]) (list a (m))))
(display (f))
