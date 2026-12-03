(library (demo unit)
  (export defer! run-deferred! unit-hook unit-function unit-function-names)
  (import (chezscheme) (demo core cells))

  (define deferred '())

  (define unit-hook (make-hook 'unit))

  (define (defer! thunk)
    (set! deferred (cons thunk deferred)))

  (define (run-deferred!)
    (let ([thunks (reverse deferred)])
      (set! deferred '())
      (for-each (lambda (x) (x)) thunks)))

  (define (unit-function unit name)
    (let ([cell (name->function-cell unit name)])
      (lambda args
        (apply (function-cell-ref cell) args))))

  (define unit-function-names
    (lambda (x)
      (filter (lambda (x) (function-cell-bound? (name->function-cell x 'main)))
        (hook-callback-names x))))

  (hook-add! unit-hook 'changes
    (lambda (x) (when (symbol? x) (defer! (lambda () (hook-run unit-hook x)))))))
