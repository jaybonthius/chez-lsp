(import (chezscheme) (check) (lsp framing))

(define (ascii s) (string->utf8 s))

;; Delivers at most chunk bytes per read, as a pipe can.
(define (chunked-port bv chunk)
  (let ([pos 0])
    (make-custom-binary-input-port "chunked"
      (lambda (target start count)
        (let ([k (fxmin count chunk (fx- (bytevector-length bv) pos))])
          (bytevector-copy! bv pos target start k)
          (set! pos (fx+ pos k))
          k))
      #f #f #f)))

(define (frames-of bv chunk)
  (let ([port (chunked-port bv chunk)])
    (let loop ([frames '()])
      (let ([f (read-frame port)])
        (if (eof-object? f) (reverse frames) (loop (cons (utf8->string f) frames)))))))

(define (framed . bodies)
  (call-with-bytevector-output-port
    (lambda (port) (for-each (lambda (b) (write-frame port (ascii b))) bodies))))

(test "frames split across reads"
  (let ([bv (framed "{\"a\":1}" "" "x\r\ny")])
    (for-each
      (lambda (chunk) (check-equal? '("{\"a\":1}" "" "x\r\ny") (frames-of bv chunk)))
      '(1 2 3 7 1000))))

(test "headers are CRLF lines; Content-Type and unknown headers are ignored"
  (check-equal? '("ab")
    (frames-of (ascii "content-length:  2 \r\nContent-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\nab") 5))
  (check-equal? '("ab")
    (frames-of (ascii "Content-Type: x\r\nContent-Length: 2\r\n\r\nab") 3)))

(define (bytevector-copy/n bv n)
  (let ([out (make-bytevector n)]) (bytevector-copy! bv 0 out 0 n) out))

(test "Content-Length counts bytes"
  (let ([bv (call-with-bytevector-output-port
              (lambda (p) (write-frame p (string->utf8 "\x3BB;\x1F600;"))))])
    (check-equal? "Content-Length: 6\r\n\r\n" (utf8->string (bytevector-copy/n bv 21)))))

(test "malformed streams raise a framing error"
  (for-each
    (lambda (s)
      (check-raises framing-error? (frames-of (ascii s) 4)))
    '("\r\n{}"
      "Content-Type: x\r\n\r\n{}"
      "Content-Length: 2\n\n{}"
      "Content-Length: two\r\n\r\n{}"
      "Content-Length: -2\r\n\r\n{}"
      "Content-Length: 2\r\nContent-Length: 2\r\n\r\n{}"
      "Content-Length 2\r\n\r\n{}"
      "Content-Length: 5\r\n\r\n{}"
      "Content-Length: 2\r\n"
      "Content-Length: 2\r"))
  (check-raises framing-error? (frames-of (make-bytevector 10000 (char->integer #\a)) 100))
  (check-raises framing-error? (frames-of (ascii "Content-Length: 2\x0;\r\n\r\n{}") 4)))

(test "oversize frames raise a framing error"
  (parameterize ([frame-max-length 3])
    (check-equal? '("abc") (frames-of (ascii "Content-Length: 3\r\n\r\nabc") 10))
    (check-raises framing-error? (frames-of (ascii "Content-Length: 4\r\n\r\nabcd") 10)))
  (check-raises framing-error? (frames-of (ascii "Content-Length: 99999999999\r\n\r\n") 10)))

(test "end of input before a header is the end of the stream"
  (check-equal? '() (frames-of #vu8() 1)))

(test-exit)
