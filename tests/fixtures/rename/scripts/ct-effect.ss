(define-syntax noisy (lambda (s) (syntax-case s () [(_ id) (begin (display (syntax->datum #'id)) (newline) #'id)])))
(define (f) (let ([x 1]) (noisy x)))
(display (f))
