(import (chezscheme) (lib a) (lib b))
(define (sum . xs) (length xs))
(display (list (total 1 2) (twice-total 3) (helper-mac 4) (sum 1 2)))
