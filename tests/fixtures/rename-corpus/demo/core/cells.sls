(library (demo core cells)
  (export make-hook hook? hook-add! hook-remove! hook-run hook-callback-names
          name->function-cell function-cell-bound? function-cell-ref function-cell-set!
          report-condition)
  (import (chezscheme))

  (define unbound-marker (list 'unbound))

  (define-record-type hook
    (fields name (mutable entries))
    (protocol (lambda (new) (lambda (name) (new name '())))))

  (define-record-type function-cell
    (fields name (mutable value))
    (protocol (lambda (new) (lambda (name) (new name unbound-marker)))))

  (define cells (make-eq-hashtable))

  (define (qualified-name unit name)
    (string->symbol (format "~a:~a" unit name)))

  (define (split-qualified-name q)
    (let* ([s (symbol->string q)]
           [i (let loop ([i 0])
                (cond
                  [(= i (string-length s)) #f]
                  [(char=? (string-ref s i) #\:) i]
                  [else (loop (+ i 1))]))])
      (if i
          (cons (string->symbol (substring s 0 i)) (string->symbol (substring s (+ i 1) (string-length s))))
          (cons 'top-level q))))

  (define (name->function-cell unit name)
    (let ([q (qualified-name unit name)])
      (or (hashtable-ref cells q #f)
          (let ([cell (make-function-cell q)])
            (hashtable-set! cells q cell)
            cell))))

  (define (function-cell-bound? cell)
    (not (eq? (function-cell-value cell) unbound-marker)))

  (define (function-cell-ref cell)
    (unless (function-cell-bound? cell)
      (let ([parts (split-qualified-name (function-cell-name cell))])
        (errorf (car parts) "~a is unbound" (cdr parts))))
    (function-cell-value cell))

  (define checker
    (lambda (predicate)
      (lambda (who v)
        (unless (predicate v)
          (assertion-violation who "unexpected value" v)))))

  (define check-procedure (checker procedure?))

  (define (function-cell-set! cell v)
    (check-procedure 'function-cell-set! v)
    (function-cell-value-set! cell v))

  (define (hook-add! hook name cb)
    (hook-entries-set! hook (cons (cons name cb) (hook-entries hook))))

  (define (hook-remove! hook name)
    (hook-entries-set! hook
      (filter (lambda (x) (not (eq? (car x) name))) (hook-entries hook))))

  (define (hook-callback-names hook)
    (let ([base (map car (hook-entries hook))])
      (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) base)))

  (define (report-condition who c)
    (let ([p (console-error-port)])
      (fprintf p "~a: " who)
      (display-condition c p)
      (newline p)))

  (define (hook-run hook . args)
    (for-each
      (lambda (entry)
        (let ([cb (cdr entry)])
          (guard (c [#t (report-condition (car entry) c)])
            (apply cb args))))
      (reverse (hook-entries hook)))))
