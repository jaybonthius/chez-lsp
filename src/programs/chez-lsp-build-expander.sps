(import (chezscheme))

(include "analysis/include/posix.ss")
(include "analysis/include/text-identity.ss")
(include "include/expander-cache.ss")
(include "expander/build.ss")

(guard (c [#t (build-failure "~a" (call-with-string-output-port (lambda (p) (display-condition c p))))])
  (run-expander-build (command-line-arguments)))
