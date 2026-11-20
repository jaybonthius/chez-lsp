(define (x-proc) 1)
(define-syntax call-x (lambda (s) (syntax-case s () [(k) (datum->syntax #'k '(x-proc))])))
(display (call-x))
