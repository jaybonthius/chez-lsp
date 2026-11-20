(import (chezscheme))
(define-syntax stx (syntax-rules () [(_ id) (begin id #'id)]))
(define (f a) (list a (syntax->datum (stx a))))
(write (f 1))
