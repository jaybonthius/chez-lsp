(import (chezscheme) (lsp server))

(define (fail fmt . args)
  (let ([err (transcoded-port (standard-error-port) (native-transcoder))])
    (apply fprintf err fmt args)
    (newline err)
    (flush-output-port err)
    (exit 2)))

(unless (and (equal? (call-with-values scheme-version-number list) '(10 4 1)) (threaded?))
  (fail "chez-lsp needs threaded Chez Scheme 10.4.1, not ~a~a"
    (scheme-version) (if (threaded?) "" " (non-threaded)")))

(exit
  (guard (c [#t (fail "chez-lsp: ~a" (call-with-string-output-port (lambda (p) (display-condition c p))))])
    (run-language-server (cdr (command-line)))))
