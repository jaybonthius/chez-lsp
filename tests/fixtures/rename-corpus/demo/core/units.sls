(library (demo core units)
  (export offer-function! load-unit! unit-functions unit-contract-items)
  (import (chezscheme) (demo core source) (demo core contracts) (demo core cells))

  (define functions (make-eq-hashtable))

  (define (unit-functions unit) (hashtable-ref functions unit '()))

  (define (offer-function! unit name form value)
    (unless (procedure? value)
      (errorf 'offer-function! "~s at ~s is not a procedure" name (syntax-source form)))
    (when (memq (private-name name) (unit-functions unit))
      (errorf 'offer-function! "argument~a: ~s is private" 1 name))
    (function-cell-set! (name->function-cell unit name) value)
    (hashtable-update! functions unit (lambda (names) (cons name names)) '()))

  (define (load-unit! unit path)
    (forget-contract-declarations! unit)
    (call-with-input-file path
      (lambda (in)
        (let loop ()
          (let ([x (read in)])
            (unless (eof-object? x)
              (when (and (pair? x) (eq? (car x) 'contract))
                (datum->declaration unit x))
              (loop)))))))

  (define (unit-contract-items unit)
    (map contract-declaration-items (unit-functions unit))))
