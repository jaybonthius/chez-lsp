(library (demo core source)
  (export syntax-source)
  (import (chezscheme))

  (define (syntax-source x)
    (let ([a (and (syntax->annotation x) (annotation-source (syntax->annotation x)))])
      (if a
          (cons (source-file-descriptor-path (source-object-sfd a)) (source-object-bfp a))
          (cons "other" 0)))))
