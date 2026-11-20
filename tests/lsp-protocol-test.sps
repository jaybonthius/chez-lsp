(import (chezscheme) (check) (analysis text) (analysis diagnostic) (analysis reader)
        (lsp protocol) (lsp state) (lsp index))

(define (position line character) (list (cons 'line line) (cons 'character character)))
(define (range a b c d) (list (cons 'start (position a b)) (cons 'end (position c d))))

(test "error conditions map to their codes"
  (check-equal? -32803 (lsp-error-code (condition->lsp-error (make-request-failed))))
  (check-equal? -32801 (lsp-error-code (condition->lsp-error (make-content-modified))))
  (check-equal? -32800 (lsp-error-code (condition->lsp-error (make-request-cancelled))))
  (check-equal? -32602 (lsp-error-code (condition->lsp-error (make-invalid-params))))
  (check-equal? -32603 (lsp-error-code (condition->lsp-error (make-error))))
  (check-equal? -32603 (lsp-error-code (condition->lsp-error 'not-a-condition)))
  (check-equal? -32002 (lsp-error-code (lsp-error server-not-initialized))))

(test "json-ref raises invalid-params for a missing key or a non-object"
  (check-equal? 1 (json-ref '((a . 1)) 'a))
  (check-equal? 'd (json-ref '((a . 1)) 'b 'd))
  (check-raises invalid-params? (json-ref '((a . 1)) 'b))
  (check-raises invalid-params? (json-ref '#(1) 'a))
  (check-raises invalid-params? (json-ref "x" 'a 'd))
  (check-equal? "s" (json-check string? "s" "a string"))
  (check-raises invalid-params? (json-check string? 5 "a string")))

(test "positions convert in both encodings"
  (let ([t (make-text "a\x1F600;b\r\nc")])
    (check-equal? (position 0 3) (offset->json t 'utf-16 2))
    (check-equal? (position 0 2) (offset->json t 'utf-32 2))
    (check-equal? 2 (json->offset t 'utf-16 (position 0 3)))
    (check-equal? 3 (json->offset t 'utf-16 (position 0 99)))
    (check-equal? 6 (json->offset t 'utf-32 (position 7 0)))
    (check-raises invalid-params? (json->offset t 'utf-16 (position -1 0)))
    (check-raises invalid-params? (json->offset t 'utf-16 '((line . 0))))
    (let-values ([(start end) (json-range->span t 'utf-16 (range 0 1 1 1))])
      (check-equal? '(1 6) (list start end)))
    (check-raises invalid-params? (json-range->span t 'utf-16 (range 1 0 0 0)))
    (check-equal? (range 0 1 1 0) (span->json-range t 'utf-16 1 5))))

(test "strict ranges refuse what lies outside the text"
  (let ([t (make-text "ab\n\x1F600;")])
    (define (strict . r)
      (let-values ([(start end) (json-range->span/strict t 'utf-16 (apply range r))])
        (list start end)))
    (check-equal? '(1 2) (strict 0 1 0 2))
    (check-equal? '(#f #f) (strict 0 1 0 3))
    (check-equal? '(#f #f) (strict 1 1 1 2))
    (check-equal? '(3 4) (strict 1 0 1 2))
    (check-equal? '(#f #f) (strict 0 2 0 1))
    (check-equal? '(#f #f) (strict 2 1 2 1))
    (check-raises invalid-params? (json-range->span/strict t 'utf-16 '((start . 1))))))

(test "the position encoding is utf-32 only when offered"
  (check-equal? 'utf-32 (negotiated-position-encoding
                          (parse-client-capabilities '((general (positionEncodings . #("utf-8" "utf-32")))))))
  (check-equal? 'utf-16 (negotiated-position-encoding (parse-client-capabilities '())))
  (check-equal? '("utf-16") (client-position-encodings (parse-client-capabilities '((general . 3)))))
  (check-equal? 'utf-16 (negotiated-position-encoding (parse-client-capabilities '#()))))

(define (nowhere path) (values #f #f))

(test "diagnostics convert with tags only when the client supports them"
  (let ([t (make-text "(x\n y)")]
        [d (make-diagnostic 'unused (severity warning) 3 4 "unused" '() (diagnostic-tag-set unnecessary))])
    (check-equal? `((range . ,(range 1 0 1 1)) (severity . 2) (code . "unused") (source . "chez-lint")
                    (message . "unused"))
                  (diagnostic->json d t 'utf-16 (parse-client-capabilities '()) nowhere))
    (check-equal? '#(1)
      (cdr (assq 'tags (diagnostic->json d t 'utf-16
                         (parse-client-capabilities '((textDocument (publishDiagnostics (tagSupport (valueSet . #(1 2)))))))
                         nowhere))))))

(test "related information is converted in its own file's text, and only for a client that supports it"
  (let* ([t (make-text "(x\n y)")]
         [other (make-text "\n\n(library (a b))")]
         [d (make-diagnostic 'ambiguous-library (severity error) 0 2 "ambiguous"
              (list (make-related "/p/a/b.sls" 11 16 "(a b) here") (make-related "/p/gone.sls" 0 1 "unreadable"))
              (diagnostic-tag-set))]
         [locate (lambda (path)
                   (if (string=? path "/p/a/b.sls") (values "file:///p/a/b.sls" other) (values #f #f)))])
    (check-equal? #f (assq 'relatedInformation (diagnostic->json d t 'utf-16 (parse-client-capabilities '()) locate)))
    (check-equal?
      `#(((location (uri . "file:///p/a/b.sls") (range . ,(range 2 9 2 14))) (message . "(a b) here")))
      (cdr (assq 'relatedInformation
             (diagnostic->json d t 'utf-16
               (parse-client-capabilities '((textDocument (publishDiagnostics (relatedInformation . #t)))))
               locate))))))

(define (change r text) (list (cons 'range r) (cons 'text text)))

(test "changes apply in order to the result of the one before"
  (let ([table (make-document-table)])
    (let-values ([(entry previous) (open-document! table "file:///a.ss" "/a.ss" "(a b)" 1)])
      (check-equal? #f previous)
      (let*-values ([(doc) (document-entry-document entry)]
                    [(new edits) (document-with-changes doc
                                   (list (change (range 0 1 0 2) "xyz") (change (range 0 0 0 0) ";") (list (cons 'text "whole")) (change (range 0 5 0 5) "!"))
                                   'utf-16 2)])
        (check-equal? "whole!" (text-string (document-text new)))
        (check-equal? 4 (length edits))
        (check-equal? 2 (document-version new))
        (check-equal? (document-generation doc) (document-generation new))
        (check-equal? #f (let-values ([(new edits) (document-with-changes doc (list (change (range 0 9 0 9) "x")) 'utf-16 2)]) new))
        (check-raises invalid-params? (document-with-changes doc (list '((text . 1))) 'utf-16 2))))))

(test "a file is read as R6RS when its first datum is a library"
  (let ([table (make-document-table)])
    (define (mode-of uri text)
      (let-values ([(entry previous) (open-document! table uri #f text 1)])
        (reader-mode-syntax (cst-mode-at (document-cst (document-entry-document entry)) 0))))
    (check-equal? 'r6rs (mode-of "file:///l.sls" "; x\n(library (l) (export) (import (rnrs)))"))
    (check-equal? 'r6rs (mode-of "file:///p.sps" "(display 1)"))
    (check-equal? 'chezscheme (mode-of "file:///s.ss" "(define x 1)"))
    (check-equal? 'chezscheme (mode-of "untitled:1" "x"))))

(test "documents are keyed by path; a reopen makes a new generation"
  (let ([table (make-document-table)])
    (let*-values ([(a previous) (open-document! table "file:///link/f.ss" "/real/f.ss" "1" 1)]
                  [(b previous) (open-document! table "file:///real/f.ss" "/real/f.ss" "2" 1)])
      (check (eq? a previous))
      (check-equal? #f (document-entry-for table "file:///link/f.ss"))
      (check (> (document-generation (document-entry-document b)) (document-generation (document-entry-document a))))
      (check-equal? #f (close-document! table "file:///link/f.ss"))
      (check (eq? b (document-entry-for table "file:///real/f.ss")))
      (check (eq? b (close-document! table "file:///real/f.ss")))
      (check-equal? '() (document-table-entries table)))))

(test "a snapshot does not see later changes"
  (let ([table (make-document-table)])
    (let-values ([(entry previous) (open-document! table "untitled:1" #f "old" 1)])
      (let ([snap (take-snapshot table 'utf-16 (parse-client-capabilities '()) #f (index-view (make-index)) '())])
        (let-values ([(new edits) (document-with-changes (document-entry-document entry) (list '((text . "new"))) 'utf-16 2)])
          (document-entry-update! entry new edits))
        (check-equal? "old" (text-string (document-text (snapshot-document snap "untitled:1"))))
        (check-equal? #f (snapshot-document snap "untitled:2"))))))

(test-exit)
