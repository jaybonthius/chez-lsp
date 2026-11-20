(library (datum)
  (export def-counter)
  (import (chezscheme))
  (define-syntax def-counter
    (lambda (x)
      (syntax-case x ()
        [(k name)
         (with-syntax ([next (datum->syntax #'k (string->symbol (format "next-~a" (syntax->datum #'name))))])
           #'(begin (define name 0) (define (next) (set! name (+ name 1)) name)))]))))
