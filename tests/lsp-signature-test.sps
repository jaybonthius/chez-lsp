(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define signature-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/l.sls" "(library (lib l) (export twice) (import (chezscheme)) (define (twice x) (* 2 x)))\n")
        (cons "main.sps"
              (string-append
                "(import (chezscheme) (lib l))\n"
                "(display (twice 5))\n"
                "(define (scale " (string (integer->char #x1D465)) " factor . rest) (* " (string (integer->char #x1D465)) " factor))\n"
                "(define pick (case-lambda [(a) a] [(a b) b]))\n"
                "(display (scale 1 2 3))\n"
                "(display (pick 1 2))\n"
                "(display (car '(1)))\n"
                "(display (list (< 1 2) (<= 1 2) (string<? \"a\" \"b\")))\n"))))

(define (position text needle k)
  (let ([at (let loop ([i 0])
              (cond
                [(> (+ i (string-length needle)) (string-length text)) (errorf 'position "~s is not in the text" needle)]
                [(string=? (substring text i (+ i (string-length needle))) needle) i]
                [else (loop (+ i 1))]))])
    (let loop ([i 0] [line 0] [column 0])
      (if (= i (+ at k))
          (list (cons 'line line) (cons 'character column))
          (if (char=? (string-ref text i) #\newline)
              (loop (+ i 1) (+ line 1) 0)
              (loop (+ i 1) line (+ column 1)))))))

(define (signature-help c uri text needle k)
  (response-result
    (request c "textDocument/signatureHelp"
      (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k))))))

(define (with-session capabilities proc)
  (let* ([p (make-project "signature" signature-project)] [c (start-server)])
    (initialize! c capabilities)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (proc c uri text))
    (stop-server! c)
    (remove-project! p)))

(define (parameter-labels help)
  (map (lambda (p) (field p 'label)) (vector->list (field (vector-ref (field help 'signatures) 0) 'parameters))))

(test "parameter offsets count UTF-16 code units under either position encoding, for a client that takes offsets"
  (for-each
    (lambda (encodings)
      (with-session `((general (positionEncodings . ,encodings))
                      (textDocument (signatureHelp (signatureInformation (parameterInformation (labelOffsetSupport . #t))))))
        (lambda (c uri text)
          (let ([help (signature-help c uri text "(scale 1 2" 9)])
            (check-equal? (string-append "(scale " (string (integer->char #x1D465)) " factor . rest)")
              (field (vector-ref (field help 'signatures) 0) 'label))
            (check-equal? '(#(7 9) #(10 16) #(19 23)) (parameter-labels help))
            (check-equal? 1 (field help 'activeParameter))))))
    '(#("utf-32" "utf-16") #("utf-16"))))

(test "a client that does not take offsets gets each parameter's text"
  (with-session '()
    (lambda (c uri text)
      (check-equal? (list (string (integer->char #x1D465)) "factor" "rest")
        (parameter-labels (signature-help c uri text "(scale 1 2" 9)))
      (check-equal? 2 (field (signature-help c uri text "(scale 1 2 3" 11) 'activeParameter)))))

(test "the active signature of a case-lambda admits the argument count, and documented procedures have theirs"
  (with-session '()
    (lambda (c uri text)
      (let ([help (signature-help c uri text "(pick 1 2" 8)])
        (check-equal? 2 (vector-length (field help 'signatures)))
        (check-equal? 1 (field help 'activeSignature)))
      (check-equal? "(car pair)" (field (vector-ref (field (signature-help c uri text "(car '(1" 5) 'signatures) 0) 'label))
      (check-equal? 'null (signature-help c uri text "(display (scale" 1)))))

(test "a documented procedure whose name holds a < gets its own forms only"
  (with-session '()
    (lambda (c uri text)
      (for-each
        (lambda (needle label)
          (let ([signatures (field (signature-help c uri text needle (string-length needle)) 'signatures)])
            (check-equal? (list label) (map (lambda (s) (field s 'label)) (vector->list signatures)))))
        '("(< " "(<= " "(string<? ")
        '("(< real1 real2 real3 ...)" "(<= real1 real2 real3 ...)" "(string<? string1 string2 string3 ...)")))))

(test "an imported procedure's signature comes from the index's summary of its library"
  (let* ([p (make-project "signature-imported" signature-project)] [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (check-equal? "(twice x)" (field (vector-ref (field (signature-help c uri text "(twice 5" 7) 'signatures) 0) 'label)))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
