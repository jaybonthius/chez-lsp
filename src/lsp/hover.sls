(library (lsp hover)
  (export hover)
  (import (chezscheme) (analysis text) (analysis reader) (lsp facts) (lsp docs)
          (lsp analysis) (analysis project) (lsp index)
          (lsp protocol) (lsp state) (lsp located))

  (define (signature-lines name parameters)
    (map (lambda (clause)
           (format "(~a~{ ~a~}~a)" name (car clause) (if (cdr clause) (format " . ~a" (cdr clause)) "")))
         parameters))

  (define (leading-comments c start)
    (let* ([tokens (cst-tokens c)]
           [first (let find ([lo 0] [hi (vector-length tokens)])
                    (if (fx= lo hi) lo
                        (let ([mid (fxsrl (fx+ lo hi) 1)])
                          (if (fx< (token-start (vector-ref tokens mid)) start) (find (fx+ mid 1) hi) (find lo mid)))))])
      (let loop ([i (fx- first 1)] [acc '()])
        (if (fx< i 0)
            acc
            (let ([tok (vector-ref tokens i)])
              (case (token-kind tok)
                [(line-comment) (loop (fx- i 1) (cons (comment-text (token-text c tok)) acc))]
                [(whitespace) (if (fx> (count-newlines (token-text c tok)) 1) acc (loop (fx- i 1) acc))]
                [else acc]))))))

  (define (count-newlines s)
    (let loop ([i 0] [n 0])
      (if (fx= i (string-length s)) n (loop (fx+ i 1) (if (char=? (string-ref s i) #\newline) (fx+ n 1) n)))))

  (define (comment-text s)
    (let loop ([i 0])
      (if (and (fx< i (string-length s)) (memv (string-ref s i) '(#\; #\space)))
          (loop (fx+ i 1))
          (string-trim-right (substring s i (string-length s))))))

  (define (string-trim-right s)
    (let loop ([n (string-length s)])
      (if (and (fx> n 0) (char-whitespace? (string-ref s (fx- n 1)))) (loop (fx- n 1)) (substring s 0 n))))

  (define shown-form-lines 4)

  (define (short-form? t start end)
    (fx< (fx- (text-offset-line t end) (text-offset-line t start)) shown-form-lines))

  (define (form-lines t start end)
    (let* ([first (text-offset-line t start)] [column (fx- start (text-line-start t first))])
      (define (line-text i)
        (let* ([from (text-line-start t i)] [to (fxmin end (text-line-end t i))])
          (let skip ([j from])
            (if (and (fx< j to) (fx< (fx- j from) column) (char=? (string-ref (text-string t) j) #\space))
                (skip (fx+ j 1))
                (text-substring t j to)))))
      (let ([first-line (text-substring t start (fxmin end (text-line-end t first)))])
        (if (short-form? t start end)
            (cons first-line (map (lambda (k) (line-text (fx+ first k 1))) (iota (fx- (text-offset-line t end) first))))
            (list (string-append first-line " ..."))))))

  (define (line-of t offset) (fx+ 1 (text-offset-line t offset)))

  (define (where p)
    (format "~a:~a" (place-path p) (line-of (place-text p) (place-start p))))

  (define (defining-form p)
    (let* ([offset (place-start p)]
           [nodes (filter (lambda (x) (and (node? x) (eq? (node-kind x) 'list) (fx< (node-start x) offset)))
                          (reverse (cst-path-at (place-cst p) offset)))]
           [form (cond
                   [(null? nodes) #f]
                   [(and (pair? (cdr nodes))
                         (let ([h (node-head-token (car nodes))]) (and h (fx= (token-start h) offset))))
                    (cadr nodes)]
                   [else (car nodes)])])
      (if form
          (values (node-start form) (node-end form))
          (values offset (place-end p)))))

  (define (library-text library)
    (if library (format "(~{~a~^ ~})" library) "the program"))

  (define (longest-backquote-run s)
    (let loop ([i 0] [run 0] [longest 0])
      (cond
        [(fx= i (string-length s)) longest]
        [(char=? (string-ref s i) #\`) (loop (fx+ i 1) (fx+ run 1) (fxmax longest (fx+ run 1)))]
        [else (loop (fx+ i 1) 0 longest)])))

  (define (code-block markdown? lines)
    (if markdown?
        (let ([fence (make-string (fxmax 3 (fx+ 1 (fold-left fxmax 0 (map longest-backquote-run lines)))) #\`)])
          (format "~ascheme\n~{~a~^\n~}\n~a" fence lines fence))
        (format "~{~a~^\n~}" lines)))

  (define (paragraphs markdown? parts)
    (format "~{~a~^\n\n~}" (filter (lambda (s) (and s (not (string=? s "")))) parts)))

  (define (link markdown? label url)
    (if markdown? (format "[~a](~a)" label url) (format "~a: ~a" label url)))

  ;; The report writes metavariables as <expression>, which Markdown would
  ;; take for HTML and hide.
  (define (markdown-escaped s)
    (let ([out (open-output-string)])
      (string-for-each
        (lambda (c)
          (when (memv c '(#\\ #\` #\* #\_ #\< #\> #\[ #\])) (write-char #\\ out))
          (write-char c out))
        s)
      (get-output-string out)))

  (define (documentation-hover markdown? d)
    (paragraphs markdown?
      (list (if (null? (documentation-forms d)) #f (code-block markdown? (documentation-forms d)))
            (if (string=? (documentation-category d) "") #f
                (format "~a in ~a" (documentation-category d) (library-text (documentation-library d))))
            (if markdown? (markdown-escaped (documentation-text d)) (documentation-text d))
            (let ([links (filter values
                           (list (and (documentation-csug-url d) (link markdown? "Chez Scheme User's Guide" (documentation-csug-url d)))
                                 (and (documentation-tspl-url d) (link markdown? "The Scheme Programming Language" (documentation-tspl-url d)))))])
              (if (null? links) #f (format "~{~a~^ · ~}" links))))))

  ;; A documented binding is found through the analysis's environment names,
  ;; which tell the library each name of the text's imports comes from.
  (define (documented name analysis)
    (let* ([f (analysis-facts analysis)]
           [e (find (lambda (e) (string=? (environment-name-name e) name)) (facts-environment-names f))])
      (and e (environment-name-library e) (documentation-for (environment-name-library e) name))))

  (define (documentation-paragraph markdown? documentation)
    (and documentation (if markdown? (markdown-escaped documentation) documentation)))

  (define (place-description markdown? p documentation)
    (let-values ([(start end) (defining-form p)])
      (let ([comments (leading-comments (place-cst p) start)])
        (paragraphs markdown?
          (list (code-block markdown? (form-lines (place-text p) start end))
                (if (null? comments) #f (format "~{~a~^\n~}" comments))
                (and (not (short-form? (place-text p) start end)) (documentation-paragraph markdown? documentation))
                (format "defined at ~a" (where p)))))))

  (define (definition-hover markdown? snap entry t)
    (let* ([name (target-name t)]
           [kind (cond
                   [(keyword-binder? t) (case (keyword-binder-role t)
                                          [(alias) "alias"]
                                          [(local) "local macro"]
                                          [else (symbol->string (keyword-binder-kind t))])]
                   [(and (definition-key? t) (eq? (definition-key-kind t) 'keyword)) "keyword"]
                   [(binder? t) (symbol->string (binder-role t))]
                   [(local-target? t) "local"]
                   [else "variable"])]
           [library (cond [(definition-key? t) (definition-key-library t)]
                          [(and (binder? t) (binder-key t)) (definition-key-library (binder-key t))]
                          [(and (keyword-binder? t) (keyword-binder-key t)) (definition-key-library (keyword-binder-key t))]
                          [else #f])]
           [generated? (or (and (definition-key? t) (definition-key-generated? t))
                           (and (binder? t) (not (binder-start t)))
                           (and (keyword-binder? t) (not (keyword-binder-start t))))]
           [places (target-places snap entry t)])
      (let-values ([(parameters documentation) (target-description snap t)])
        (paragraphs markdown?
          (list (code-block markdown? (if parameters (signature-lines name parameters) (list name)))
                (format "~a~a" kind (if library (format " in ~a" (library-text library)) ""))
                (cond
                  [(null? places) (documentation-paragraph markdown? documentation)]
                  [generated?
                   (let ([p (car places)])
                     (paragraphs markdown?
                       (list (format "made by the form at ~a:" (where p))
                             (code-block markdown? (form-lines (place-text p) (place-start p) (place-end p))))))]
                  [else (place-description markdown? (car places) documentation)]))))))

  (define (import-hover markdown? snap entry c tok)
    (let* ([layout (document-layout (snapshot-entry-document entry))]
           [spec (import-spec-at c tok)])
      (and spec
           (let ([path (imported-library-path entry spec)])
             (paragraphs markdown?
               (list (code-block markdown? (list (format "(~{~a~^ ~})" (import-spec-library-name spec))))
                     (if path (format "resolved to ~a" path) "built into Chez Scheme or not found")
                     (and path layout (root-rule layout path))))))))

  (define (root-rule layout path)
    (case (project-layout-source layout)
      [(explicit) "its directory is configured in .cz"]
      [(akku) "its directory is Akku's .akku/lib"]
      [else
       (let ([f (find (lambda (f) (and (library-file-root f) (string=? (library-file-path f) path)))
                      (project-layout-library-files layout))])
         (if f
             (format "its root ~a is inferred from the header of ~a" (library-file-root f) (library-file-path f))
             #f))]))

  (define (stale-note entry)
    (let ([a (snapshot-entry-good-analysis entry)] [doc (snapshot-entry-document entry)])
      (and a (not (string=? (analysis-text-hash a) (text-hash (document-text doc))))
           "(from an earlier version of this file)")))

  (define (hover snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)] [t (document-text doc)]
                 [markdown? (client-markdown-hover? (snapshot-capabilities snap))]
                 [tok (cursor-symbol-token c offset)]
                 [a (snapshot-entry-good-analysis entry)]
                 [facts (if tok (cursor-facts entry tok) '())]
                 [target (and (pair? facts) (fact-target (car facts)))]
                 [content
                  (cond
                    [(not tok) #f]
                    [(or (binder? target) (keyword-binder? target) (definition-key? target) (local-target? target))
                     (definition-hover markdown? snap entry target)]
                    [(and (or (symbol? target) (eq? target 'builtin)) a)
                     (let ([d (documented (symbol-token-name c tok) a)])
                       (and d (documentation-hover markdown? d)))]
                    [(import-hover markdown? snap entry c tok) => values]
                    [else #f])])
            (if content
                (list (cons 'contents
                        (list (cons 'kind (if markdown? "markdown" "plaintext"))
                              (cons 'value (paragraphs markdown? (list content (stale-note entry))))))
                      (cons 'range (span->json-range t (snapshot-encoding snap) (token-start tok) (token-end tok))))
                'null))))))
