(import (chezscheme))
(define-record-type (point mk-point point?) (fields (immutable x point-x)))
(define p (mk-point 1))
(display (list (point-x p) (record-type-name (record-rtd p))))
