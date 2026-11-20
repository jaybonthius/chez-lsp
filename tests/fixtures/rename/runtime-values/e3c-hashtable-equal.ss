(import (chezscheme))
(define name #f)
(define-syntax note
  (lambda (s)
    (syntax-case s ()
      [(_ id) (set! name (syntax->datum #'id)) #'id])))
(define (f) (let ([x 1]) (note x)))
(define-syntax m
  (lambda (s)
    (let ([h (make-hashtable equal-hash equal?)])
      (hashtable-set! h 7 name)
      #`(hashtable-ref (quote #,h) 7 #f))))
(write (list (f) (m)))
