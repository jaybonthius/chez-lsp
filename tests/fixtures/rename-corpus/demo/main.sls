(library (demo main)
  (export main)
  (import (chezscheme) (demo version) (demo build units) (demo core units))

  (define (main args)
    (cond
      [(member "--version" args) (printf "demo ~a~%" demo-version)]
      [else
       (for-each
         (lambda (built) (load-unit! (car built) (string-append (core-contracts-directory) "/" (cdr built))))
         (build-units! "units"))])))
