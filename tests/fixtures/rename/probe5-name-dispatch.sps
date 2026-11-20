(import (chezscheme))
(define-syntax show-name (lambda (s) (syntax-case s () [(_ id) (with-syntax ([n (symbol->string (syntax->datum #'id))]) #'(list id n))])))
(define (f) (let ([x 1]) (show-name x)))
(display (f))
