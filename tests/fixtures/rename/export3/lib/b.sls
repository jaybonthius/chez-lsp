(library (lib b) (export twice-total) (import (chezscheme) (lib a))
  (define (twice-total x) (* 2 (total x))))
