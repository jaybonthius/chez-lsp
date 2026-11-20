(import (chezscheme) (L))
(define (f) (let ([x 1]) (bx x)))
(write (list (f) (the-cell-value)))
