(import (chezscheme) (check) (lsp-client) (analysis posix) (analysis path))

(define-syntax with-server
  (syntax-rules ()
    [(_ (c) body ...)
     (let ([c (start-server '("--test"))])
       (dynamic-wind void (lambda () (initialize! c) body ...) (lambda () (stop-server! c))))]))

(define root
  (let ([dir (format "/tmp/chez-tools-lsp-format-test-~a" (process-id))])
    (system (format "rm -rf ~a; mkdir -p ~a/styled" dir dir))
    dir))

(define (write-file! path s)
  (call-with-output-file path (lambda (out) (put-string out s)) 'truncate))

(define plain-uri (path->uri (string-append root "/a.ss")))
(define styled-uri (path->uri (string-append root "/styled/b.ss")))

(define (text-document uri) (list (cons 'textDocument (list (cons 'uri uri)))))

(define (pos line character) (list (cons 'line line) (cons 'character character)))

(define (span start-line start-character end-line end-character)
  (list (cons 'start (pos start-line start-character)) (cons 'end (pos end-line end-character))))

(define formatting-options (list (cons 'tabSize 8) (cons 'insertSpaces #f)))

(define (format-document c uri)
  (request c "textDocument/formatting" (append (text-document uri) (list (cons 'options formatting-options)))))

(define (format-range c uri range)
  (request c "textDocument/rangeFormatting"
    (append (text-document uri) (list (cons 'range range) (cons 'options formatting-options)))))

(define (format-on-type c uri line character ch)
  (request c "textDocument/onTypeFormatting"
    (append (text-document uri) (list (cons 'position (pos line character)) (cons 'ch ch) (cons 'options formatting-options)))))

;; Edits are applied from the last, so earlier positions stay valid.
(define (apply-json-edits text edits)
  (define (offset-of position)
    (let loop ([i 0] [line 0])
      (if (= line (field position 'line))
          (+ i (field position 'character))
          (loop (+ 1 (let find ([j i]) (if (char=? (string-ref text j) #\newline) j (find (+ j 1))))) (+ line 1)))))
  (fold-left
    (lambda (text e)
      (let ([start (offset-of (field e 'range 'start))] [end (offset-of (field e 'range 'end))])
        (string-append (substring text 0 start) (field e 'newText) (substring text end (string-length text)))))
    text
    (reverse (vector->list edits))))

(define unformatted "(define (f x)\n(let ([y 1])\n(g x\ny)))\n")

(test "formatting a document returns the edits that format it, whatever the editor's options"
  (with-server (c)
    (open-document! c plain-uri 1 unformatted)
    (check-equal? "(define (f x)\n  (let ([y 1])\n    (g x\n      y)))\n"
      (apply-json-edits unformatted (response-result (format-document c plain-uri))))))

(test "a document that does not read is refused with the reader's diagnostic"
  (with-server (c)
    (open-document! c plain-uri 1 "(define (f x)\n(g x)\n")
    (let ([r (format-document c plain-uri)])
      (check-equal? -32803 (response-error-code r))
      (check-equal? "cannot format: unexpected end-of-file reading list at line 1" (field r 'error 'message)))))

(test "range formatting changes only the range's lines, and works above a problem"
  (with-server (c)
    (open-document! c plain-uri 1 "(f\nx\ny\nz)\n(g))\n")
    (check-equal? "(f\n  x\n  y\nz)\n(g))\n"
      (apply-json-edits "(f\nx\ny\nz)\n(g))\n" (response-result (format-range c plain-uri (span 1 0 3 0)))))
    (check-equal? -32803 (response-error-code (format-range c plain-uri (span 4 0 4 2))))))

(test "on-type formatting indents the new line after Enter, inside an unclosed form"
  (with-server (c)
    (open-document! c plain-uri 1 "(define (f x)\n\n")
    (check-equal? (vector (list (cons 'range (span 1 0 1 0)) (cons 'newText "  ")))
      (response-result (format-on-type c plain-uri 1 0 "\n")))))

(test "on-type formatting answers no edit below an unmatched closer, or inside a string"
  (with-server (c)
    (open-document! c plain-uri 1 "(a))\n\n(f \"x\n  y\")\n")
    (check-equal? (vector) (response-result (format-on-type c plain-uri 1 0 "\n")))
    (check-equal? (vector) (response-result (format-on-type c plain-uri 3 0 "\n")))))

(test "the project's style is used, and a document that is not open has no edits"
  (write-file! (string-append root "/styled/.chez-tools") "(root)\n(format (head-alone 1) (indent (my-let 1)))\n")
  (with-server (c)
    (open-document! c styled-uri 1 "(foo\nx)\n(my-let ()\nx)\n")
    (check-equal? "(foo\n x)\n(my-let ()\n  x)\n"
      (apply-json-edits "(foo\nx)\n(my-let ()\nx)\n" (response-result (format-document c styled-uri))))
    (check-equal? 'null (response-result (format-document c (path->uri (string-append root "/closed.ss")))))))

(system (format "rm -rf ~a" root))
(test-exit)
