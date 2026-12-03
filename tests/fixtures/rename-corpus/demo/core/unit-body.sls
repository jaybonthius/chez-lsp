(library (demo core unit-body)
  (export unit-body)
  (import (chezscheme))

  (define-syntax unit-body
    (lambda (x)
      (define definition-name
        (lambda (y)
          (syntax-case y (define define-syntax)
            [(define (name . formals) e ...) #'name]
            [(define name e ...) (identifier? #'name) #'name]
            [(define-syntax name e) #f]
            [_ #f])))
      (syntax-case x ()
        [(_ form ...)
         (let ([body #'(form ...)])
           (let ([first (and (pair? body) (car body))])
             (when (and first (not (definition-name first)))
               (syntax-violation 'unit-body "the first form must have the shape of a definition" x first)))
           (with-syntax ([(name ...) (filter values (map definition-name body))])
             #'(lambda () form ... (list (cons 'name name) ...))))]))))
