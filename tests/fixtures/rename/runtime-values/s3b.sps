(import (chezscheme))
(define-syntax m
  (lambda (s)
    (syntax-case s ()
      [(_ id) (let ([h (make-eq-hashtable)])
                (hashtable-set! h (string->symbol "kk") 'const)
                #`(list id (hashtable-ref (quote #,h) 'k #f)))])))
(define (f) (let ([x 1]) (m x)))
(write (f))
