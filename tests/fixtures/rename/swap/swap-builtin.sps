(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(k p)
       (let ([is-car (free-identifier=? #'p (datum->syntax #'k 'car))]
             [is-cdr (free-identifier=? #'p (datum->syntax #'k 'cdr))])
         (cond [is-car #'(list p 'first)] [is-cdr #'(list p 'rest)] [else #'(list p 'neither)]))])))
(define (f) (let ([car 1]) (m car)))
(display (f))
