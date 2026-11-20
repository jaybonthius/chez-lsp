(import (chezscheme))
(define-record-type point (fields (immutable x px) (immutable y py)))
(define p (make-point 1 2))
(display (list (px p) (py p)))
