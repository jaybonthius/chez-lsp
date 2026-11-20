(import (chezscheme) (for (helpers) expand))
(define-syntax which
  (lambda (s)
    (syntax-case s ()
      [(_ k) (if (else-clause? #'k) #''else-matched #''no-match)])))
(write (which else))
