(library (lsp signature)
  (export signature-help)
  (import (chezscheme) (analysis reader) (lsp facts) (lsp docs)
          (lsp protocol) (lsp state) (lsp located) (lsp names))

  (define-record-type signature
    (nongenerative) (sealed #t)
    (fields label parameters rest?))

  (define (clause-signature name clause)
    (define (add label p spans)
      (let ([start (fx+ (string-length label) 1)])
        (values (string-append label " " p) (cons (cons start (fx+ start (string-length p))) spans))))
    (let loop ([ps (car clause)] [label (string-append "(" name)] [spans '()])
      (if (null? ps)
          (let-values ([(label spans) (if (cdr clause) (add (string-append label " .") (cdr clause) spans) (values label spans))])
            (make-signature (string-append label ")") (reverse spans) (and (cdr clause) #t)))
          (let-values ([(label spans) (add label (car ps) spans)])
            (loop (cdr ps) label spans)))))

  (define (admits? sig count)
    (let ([n (length (signature-parameters sig))])
      (if (signature-rest? sig) (fx>= count (fx- n 1)) (fx= count n))))

  (define (utf16-offset s i)
    (let loop ([j 0] [units 0])
      (if (fx= j i) units (loop (fx+ j 1) (fx+ units (if (fx> (char->integer (string-ref s j)) #xFFFF) 2 1))))))

  ;; Parameter offsets count UTF-16 code units whatever position encoding
  ;; the client chose, and are sent only to a client that takes them.
  (define (signature->json sig offsets? active)
    (let ([label (signature-label sig)])
      (list (cons 'label label)
            (cons 'parameters
              (list->vector
                (map (lambda (span)
                       (list (cons 'label
                               (if offsets?
                                   (vector (utf16-offset label (car span)) (utf16-offset label (cdr span)))
                                   (substring label (car span) (cdr span))))))
                     (signature-parameters sig))))
            (cons 'activeParameter
              (let ([n (length (signature-parameters sig))])
                (if (fx= n 0) 0 (fxmin active (fx- n 1))))))))

  (define (datum-end x) (if (token? x) (token-end x) (node-end x)))

  (define (documented-signatures d name)
    (map (lambda (s) (make-signature (form-signature-form s) (form-signature-parameters s) (form-signature-rest? s)))
         (filter (lambda (s) (string=? (form-signature-head s) name)) (documentation-signatures d))))

  (define (description-signatures name parameters documentation)
    (cond
      [parameters (map (lambda (cl) (clause-signature name cl)) parameters)]
      [documentation (documented-signatures documentation name)]
      [else '()]))

  (define (head-signatures snap entry c head lists)
    (let* ([facts (cursor-facts entry head)] [target (and (pair? facts) (fact-target (car facts)))] [name (symbol-token-name c head)])
      (define (in-scope)
        (let ([n (find (lambda (n) (string=? (scope-name-name n) name)) (names-in-scope entry c))])
          (if n (description-signatures name (scope-name-parameters n) (scope-name-documentation n)) '())))
      (cond
        [(not target)
         (let-values ([(parameters documentation) (called-name-description entry c head lists)])
           (description-signatures name parameters documentation))]
        [(symbol? target) (in-scope)]
        [else
          (let-values ([(parameters documentation) (target-description snap target)])
            ;; The library may not be indexed yet. A definition in no
            ;; library is a script's own, which no import describes.
            (if (or parameters (not (definition-key? target)) (not (definition-key-library target)))
                (description-signatures name parameters #f)
                (in-scope)))])))

  (define (signature-help snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)]
                 [context (cst-cursor-context c offset)]
                 [lists (cursor-context-open-lists context)]
                 [call (and (eq? (cursor-context-region context) 'code) (pair? lists) (car lists))]
                 [head (and call (node-head-token call))])
            (if (not (and head (memq (token-kind head) '(symbol gensym primitive)) (fx< (token-end head) offset)))
                'null
                (let* ([arguments (cdr (vector->list (node-data call)))]
                       [active (let loop ([as arguments] [i 0])
                                 (cond
                                   [(null? as) i]
                                   [(fx<= offset (datum-end (car as))) i]
                                   [else (loop (cdr as) (fx+ i 1))]))]
                       [count (fxmax (length arguments) (fx+ active 1))]
                       [signatures (head-signatures snap entry c head lists)])
                  (if (null? signatures)
                      'null
                      (let ([offsets? (client-label-offset-support? (snapshot-capabilities snap))]
                            [chosen (let loop ([ss signatures] [i 0])
                                      (cond [(null? ss) 0] [(admits? (car ss) count) i] [else (loop (cdr ss) (fx+ i 1))]))])
                        (list (cons 'signatures
                                (list->vector (map (lambda (sig) (signature->json sig offsets? active)) signatures)))
                              (cons 'activeSignature chosen)
                              (cons 'activeParameter
                                (let ([n (length (signature-parameters (list-ref signatures chosen)))])
                                  (if (fx= n 0) 0 (fxmin active (fx- n 1)))))))))))))))
