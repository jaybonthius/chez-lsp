(library (L) (export bx shared-string) (import (chezscheme))
  (define-syntax bx
    (let ([str (string #\a)])
      (lambda (s)
        (syntax-case s ()
          [(_) #`(quote #,str)]
          [(_ id) #`(begin id (quote #,(if (eq? (syntax->datum #'id) 'x) str (string #\a))))]))))
  (define (shared-string) (bx)))
