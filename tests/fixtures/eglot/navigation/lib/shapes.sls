(library (lib shapes)
  (export area my-when)
  (import (chezscheme))

  (define (area x) (* x x))

  (define-syntax my-when
    (syntax-rules ()
      [(_ c e ...) (if c (begin e ...) (void))])))
