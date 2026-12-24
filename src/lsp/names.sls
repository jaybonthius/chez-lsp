(library (lsp names)
  (export
    latest-analysis
    names-in-scope scope-name-name scope-name-keyword? scope-name-parameters scope-name-documentation
    names-bound-in-text called-name-description)
  (import (chezscheme) (analysis reader) (lsp facts) (lsp docs) (lsp analysis) (lsp state) (lsp located))

  (define (latest-analysis entry c)
    (let ([m (snapshot-entry-repaired-map entry)])
      (if (and m (snapshot-entry-repaired-analysis entry) (fx> (vector-length (cst-diagnostics c)) 0))
          (values (snapshot-entry-repaired-analysis entry) m)
          (values (snapshot-entry-good-analysis entry) (snapshot-entry-good-map entry)))))

  (define-record-type scope-name
    (nongenerative) (sealed #t)
    (fields name keyword? parameters documentation))

  ;; A text that does not read is not analysed again when it cannot be
  ;; repaired, so what an import gave is left out once the text has lost
  ;; the import.
  (define (names-in-scope entry c)
    (let*-values ([(a m) (latest-analysis entry c)] [(f) (and a (analysis-facts a))])
      (if (not f)
          '()
          (let ([written (cst-imported-libraries c)] [gone (make-hashtable string-hash string=?)])
            (define (kept? import)
              (let ([library (imported-names-library import)])
                (or (not library) (member (map symbol->string library) written))))
            (define (documentation library name) (and library (documentation-for library name)))
            (let-values ([(imports lost) (partition kept? (facts-imported-names f))])
              (for-each
                (lambda (import)
                  (for-each (lambda (n) (hashtable-set! gone (imported-name-name n) #t)) (imported-names-names import)))
                lost)
              (append
                (map (lambda (name) (make-scope-name name #f #f #f)) (facts-defined-names f))
                (fold-right
                  (lambda (import rest)
                    (fold-right
                      (lambda (n rest)
                        (cons (make-scope-name (imported-name-name n) (imported-name-keyword? n) (imported-name-parameters n)
                                (documentation (imported-names-library import) (imported-name-name n)))
                              rest))
                      rest (imported-names-names import)))
                  '() imports)
                (filter values
                  (map (lambda (e)
                         (let ([name (environment-name-name e)])
                           (and (not (hashtable-contains? gone name))
                                (make-scope-name name #f #f (documentation (environment-name-library e) name)))))
                       (facts-environment-names f)))))))))

  (define (list-node? x) (and (node? x) (eq? (node-kind x) 'list)))
  (define (elements x) (vector->list (node-data x)))

  (define (symbol-name c x)
    (and (token? x) (memq (token-kind x) '(symbol gensym primitive)) (symbol-token-name c x)))

  (define (head-name c x) (and (list-node? x) (symbol-name c (node-head-token x))))

  (define variable-binding-forms
    '("lambda" "trace-lambda" "let" "let*" "letrec" "letrec*" "let-values" "let*-values" "trace-let" "rec" "do" "guard"
      "with-syntax" "let-syntax" "letrec-syntax" "fluid-let-syntax"))
  (define clause-binding-forms '("case-lambda" "trace-case-lambda" "syntax-case" "syntax-rules"))
  (define forms-defining-several '("define-values" "define-record-type" "define-record" "define-structure"))

  (define (definition-form? head)
    (and head
         (or (string=? head "alias")
             (let ([n (string-length head)])
               (let loop ([i 0])
                 (and (fx<= (fx+ i 6) n)
                      (or (string=? (substring head i (fx+ i 6)) "define") (loop (fx+ i 1)))))))))

  ;; A file with an error has no facts about its own bindings, so they are
  ;; read from the text. A macro whose shape is not known may bind what its
  ;; first parts name.
  (define (written-binding c lists name macro?)
    (define (named? x) (let ([n (symbol-name c x)]) (and n (string=? n name))))
    (define (names? x) (or (named? x) (and (list-node? x) (exists names? (elements x)))))
    (define (defined x)
      (let ([head (head-name c x)] [parts (if (list-node? x) (elements x) '())])
        (cond
          [(or (not head) (null? (cdr parts))) #f]
          [(string=? head "begin") (exists defined (cdr parts))]
          [(string=? head "module")
           (and (exists (lambda (part) (and (list-node? part) (exists named? (elements part))))
                        (list-head (cdr parts) (fxmin 2 (length (cdr parts)))))
                (or (exists defined (cdr parts)) #t))]
          [(not (definition-form? head)) #f]
          [(named? (cadr parts)) (cons (cadr parts) x)]
          [(not (list-node? (cadr parts))) #f]
          [(and (pair? (elements (cadr parts))) (named? (car (elements (cadr parts))))) (cons (car (elements (cadr parts))) x)]
          [else (and (member head forms-defining-several) (names? (cadr parts)))])))
    (define (parts-name? parts)
      (exists (lambda (part)
                (or (named? part) (and (list-node? part) (pair? (elements part)) (names? (car (elements part))))))
              parts))
    (define (header-names? x) (or (named? x) (and (list-node? x) (parts-name? (elements x)))))
    (define (bound-in form parent)
      (let ([head (head-name c form)] [parts (elements form)])
        (or (exists defined parts)
            (let ([owner (and parent (head-name c parent))])
              (and owner (pair? parts) (or (member owner clause-binding-forms) (and (not head) (macro? owner)))
                   (not (and (string=? owner "syntax-case") (eq? form (cadr (elements parent)))))
                   (names? (car parts))))
            (and head (pair? (cdr parts))
                 (cond
                   [(definition-form? head)
                    (and (list-node? (cadr parts)) (pair? (elements (cadr parts))) (parts-name? (cdr (elements (cadr parts)))))]
                   [(or (member head variable-binding-forms) (macro? head))
                    (or (header-names? (cadr parts))
                        (and (symbol-name c (cadr parts)) (pair? (cddr parts)) (header-names? (caddr parts))))]
                   [else #f])))))
    (let loop ([forms (append lists (list (cst-root c)))])
      (and (pair? forms)
           (or (bound-in (car forms) (and (pair? (cdr forms)) (cadr forms))) (loop (cdr forms))))))

  (define (macro-check f scope)
    (let ([macros (make-hashtable string-hash string=?)])
      (for-each (lambda (s) (when (scope-name-keyword? s) (hashtable-set! macros (scope-name-name s) #t))) scope)
      (for-each (lambda (b) (hashtable-set! macros (keyword-binder-name b) #t)) (facts-keyword-binders f))
      (lambda (name) (hashtable-contains? macros name))))

  ;; Only a name the text holds can be bound in it, and looking for a
  ;; binding of each name in scope would be slow in a long file.
  (define (names-bound-in-text f scope c lists)
    (let ([written (make-hashtable string-hash string=?)] [macro? (macro-check f scope)])
      (vector-for-each
        (lambda (tok) (let ([name (symbol-name c tok)]) (when name (hashtable-set! written name #t))))
        (cst-tokens c))
      (lambda (name) (and (hashtable-contains? written name) (written-binding c lists name macro?) #t))))

  (define (in-long-quotation? c lists)
    (let loop ([inner (car lists)] [outer (cdr lists)])
      (and (pair? outer)
           (or (equal? (head-name c (car outer)) "quote")
               (and (pair? (cdr outer)) (equal? (head-name c (cadr outer)) "case")
                    (eq? inner (car (elements (car outer)))) (not (eq? (car outer) (cadr (elements (cadr outer))))))
               (loop (car outer) (cdr outer))))))

  (define (written-parameters c definition)
    (let* ([header (cadr (elements definition))] [items (if (list-node? header) (cdr (elements header)) '())]
           [names (map (lambda (x) (symbol-name c (if (list-node? x) (node-head-token x) x))) items)])
      (and (list-node? header) (string=? (head-name c definition) "define") (for-all values names)
           (if (exists (lambda (x) (and (token? x) (eq? (token-kind x) 'dot))) (vector->list (node-children header)))
               (list (cons (list-head names (fx- (length names) 1)) (car (last-pair names))))
               (list (cons names #f))))))

  ;; The text does not show a definition that a macro makes, and one it has
  ;; lost since the analysis is no longer the file's.
  (define (analysed-definition entry name)
    (let* ([a (snapshot-entry-good-analysis entry)] [f (and a (analysis-facts a))])
      (and f
           (find (lambda (b)
                   (and (memq (binder-role b) '(definition top-level)) (string=? (binder-name b) name)
                        (string=? (binder-path b) (facts-path f))
                        (or (not (binder-start b)) (current-span entry (binder-start b) (binder-end b)))))
                 (facts-binders f)))))

  ;; Nothing is said of a name whose binding the text leaves in doubt, since
  ;; a wrong hint is worse than none.
  (define (called-name-description entry c head lists)
    (let*-values ([(a m) (latest-analysis entry c)] [(f) (and a (analysis-facts a))]
                  [(name) (symbol-token-name c head)] [(scope) (names-in-scope entry c)])
      (define (named n) (find (lambda (s) (string=? (scope-name-name s) n)) scope))
      (cond
        [(or (not f) (cst-quoted-data? c head) (in-long-quotation? c lists)) (values #f #f)]
        [(written-binding c lists name (macro-check f scope))
         => (lambda (binding)
              (values
                (and (pair? binding) (not (eq? (car binding) head))
                     (or (written-parameters c (cdr binding))
                         (let ([b (find binder? (cursor-facts entry (car binding)))]) (and b (binder-parameters b)))))
                #f))]
        [(analysed-definition entry name) => (lambda (b) (values (binder-parameters b) #f))]
        [(named name) => (lambda (s) (values (scope-name-parameters s) (scope-name-documentation s)))]
        [else (values #f #f)]))))
