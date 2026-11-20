(import (chezscheme))
(define r
  (let-syntax ([k (lambda (s) #''outer)])
    (let ([other #'k])
      (let-syntax ([j (lambda (s) #''inner)])
        (free-identifier=? #'k other)))))
(write r)
