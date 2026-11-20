(import (chezscheme))
(define name #f)
(define-syntax note
  (lambda (s)
    (syntax-case s ()
      [(_ id) (set! name (syntax->datum #'id)) #'id])))
(define (f) (let ([x 1]) (note x)))
(define-syntax m
  (lambda (s)
    #`((quote #,(parameterize ([current-expand sc-expand])
                  (compile `(lambda () ,(string-length (symbol->string name)))))))))
(write (list (f) (m)))
