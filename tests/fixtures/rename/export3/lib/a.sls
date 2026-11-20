(library (lib a) (export total helper-mac) (import (chezscheme))
  (define (total . xs) (apply + xs))
  (define-syntax helper-mac (syntax-rules () [(_ e) (total e e)])))
