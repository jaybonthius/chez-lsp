(import (chezscheme))
(define y 2)
(define s #'x)
(write (guard (c [#t 'unbound]) (eval s)))
