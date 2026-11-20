(library (helpers)
  (export else-clause?)
  (import (chezscheme))
  (define (else-clause? id) (free-identifier=? id #'else)))
