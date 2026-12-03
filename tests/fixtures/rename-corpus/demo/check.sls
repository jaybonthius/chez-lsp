(library (demo check)
  (export run-test check-equal? check-true check-false check-raises test-failures)
  (import (chezscheme))

  (define failures 0)

  (define (test-failures) failures)

  (define (fail fmt . args)
    (set! failures (+ failures 1))
    (apply printf fmt args)
    (newline))

  (define check-raises
    (lambda (thunk)
      (let ([raised (guard (c [#t #t]) (thunk) #f)])
        (unless raised (fail "expected ~s to raise" thunk))
        (if raised 'raised 'returned))))

  (define run-test
    (lambda (name thunk)
      (let ([failures-before failures])
        (thunk)
        (printf "~a: ~a~%" name (if (= failures failures-before) "ok" "failed")))))

  (define (check-equal? expected actual)
    (unless (equal? expected actual)
      (fail "expected ~s, got ~s" expected actual)))

  (define check-true
    (lambda (x)
      (unless x (fail "expected true, got ~s" x))))

  (define check-false
    (lambda (x)
      (when x (fail "expected false, got ~s" x)))))
