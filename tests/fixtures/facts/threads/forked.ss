(define-syntax m
  (lambda (x)
    (syntax-case x ()
      [(_ id other) (begin (thread-join (fork-thread (lambda () (eval (list 'lambda '() (syntax->annotation #'other)))))) #'(define id 2))])))
(m y f)
(define (f) y)
