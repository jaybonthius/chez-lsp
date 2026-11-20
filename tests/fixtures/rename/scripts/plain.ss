(define-syntax m (syntax-rules () [(_ e) (list x e)]))
(define x 1)
(define (g v) (+ v x))
(display (list (m 2) (g 3)))
