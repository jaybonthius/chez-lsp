(define x 1)
(display (list x (eval 'x) (eval (string->symbol "x"))))
