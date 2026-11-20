(define-syntax swap!
  (syntax-rules ()
    [(_ a b) (let ([tmp a]) (set! a b) (set! b tmp))]))
(define (rotate! v)
  (let ([a (vector-ref v 0)] [b (vector-ref v 1)] [c (vector-ref v 2)] [d (vector-ref v 3)])
    (swap! a b) (swap! b c) (swap! c d)
    (vector a b c d)))
