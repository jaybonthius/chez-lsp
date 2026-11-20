(library (lsp json)
  (export
    ;; reading and writing
    json-read-bytevector json-write json->bytevector json-object? json-value? json-lone-surrogate?
    ;; limits
    json-max-depth json-max-string-length json-max-number-length
    ;; errors
    &json-error make-json-error json-error? json-error-offset)
  (import (chezscheme))
  (include "include/json.ss"))
