(library (lsp highlight)
  (export document-highlights)
  (import (chezscheme) (lsp facts) (lsp index) (lsp protocol) (lsp state)
          (lsp located))

  (define read-kind 2)
  (define write-kind 3)

  (define (highlight-json doc encoding x span)
    (list (cons 'range (span->json-range (document-text doc) encoding (car span) (cdr span)))
          (cons 'kind (if (or (reference? x) (summary-reference? x)) read-kind write-kind))))

  ;; Highlights are requested on every pause of the cursor, so a session
  ;; without macro navigation answers null rather than refusing.
  (define (document-highlights snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)]
                 [tok (cursor-symbol-token (document-cst doc) offset)]
                 [targets (filter (lambda (x) (not (or (symbol? x) (eq? x 'builtin))))
                            (if tok (map fact-target (cursor-facts entry tok)) '()))])
            (if (null? targets)
                'null
                (let ([seen (make-hashtable equal-hash equal?)]
                      [matching (facts-in-document entry
                                  (lambda (x) (exists (lambda (t) (target=? t (fact-target x))) targets)))])
                  (list->vector
                    (filter values
                      (map (lambda (fact+span)
                             (let ([span (cdr fact+span)])
                               (and (not (hashtable-ref seen span #f))
                                    (begin
                                      (hashtable-set! seen span #t)
                                      (highlight-json doc (snapshot-encoding snap) (car fact+span) span)))))
                           (list-sort (lambda (a b) (< (cadr a) (cadr b))) matching)))))))))))
