(import (chezscheme))
(define name #f)
(define-syntax note
  (lambda (s)
    (syntax-case s ()
      [(_ id) (set! name (syntax->datum #'id)) #'id])))
(define (f) (let ([x 1]) (note x)))
(define-syntax m
  (lambda (s)
    (let ([h (make-hashtable (lambda (k) 0) equal?)])
      (for-each (lambda (k) (hashtable-set! h k #t)) (if (eq? name 'x) '(1 2 3) '(3 2 1)))
      #`(hashtable-keys (quote #,h)))))
(write (list (f) (m)))
