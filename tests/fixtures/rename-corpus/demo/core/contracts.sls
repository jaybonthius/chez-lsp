(library (demo core contracts)
  (export datum->declaration declaration? declaration-name contract-declaration-home
          contract-declaration-items forget-contract-declarations! private-name)
  (import (chezscheme))

  (define-record-type declaration
    (fields name home items))

  (define declarations (make-eq-hashtable))

  (define (condition->string c)
    (call-with-string-output-port (lambda (p) (display-condition c p))))

  (define (contract-item-source item)
    (if (and (pair? item) (string? (cdr item))) (cdr item) "contracts"))

  (define (datum->declaration home datum)
    (guard (c [(error? c) (errorf 'datum->declaration "~a: ~a" home (condition->string c))])
      (unless (and (pair? datum) (eq? (car datum) 'contract) (pair? (cdr datum)) (symbol? (cadr datum)))
        (errorf #f "not a contract: ~s" datum))
      (let ([d (make-declaration (cadr datum) home (cddr datum))])
        (hashtable-set! declarations (cadr datum) d)
        d)))

  (define (contract-declaration-home name)
    (let ([d (hashtable-ref declarations name #f)])
      (and d (declaration-home d))))

  (define (contract-declaration-items name)
    (let ([d (hashtable-ref declarations name #f)])
      (if d (map contract-item-source (declaration-items d)) '())))

  (define (forget-contract-declarations! home)
    (let-values ([(names ds) (hashtable-entries declarations)])
      (vector-for-each
        (lambda (name d) (when (equal? (declaration-home d) home) (hashtable-delete! declarations name)))
        names ds)))

  (define (private-name name)
    (string->symbol (string-append "%" (symbol->string name)))))
