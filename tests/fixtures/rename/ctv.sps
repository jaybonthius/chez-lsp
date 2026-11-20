(import (chezscheme))
(define-syntax info (make-compile-time-value 'outer))
(define-syntax get
  (lambda (s)
    (lambda (lookup)
      (syntax-case s ()
        [(k) (datum->syntax #'k (list 'quote (lookup (datum->syntax #'k 'info))))]))))
(define (f) (let ([inner 5]) (list inner (get))))
(write (f))
