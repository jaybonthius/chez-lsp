(import (chezscheme))
(define r
  (let-syntax ([k (lambda (s) #''outer)])
    (let-syntax ([j (lambda (s) #''inner)])
      (guard (c [#t (list 'error (condition-message c))])
        (eval #'(k))))))
(write r)
