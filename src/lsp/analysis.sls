(library (lsp analysis)
  (export
    ;; requests
    make-analysis-request analysis-request? analysis-request-payload analysis-request-path analysis-request-kind
    analysis-request-kind-guessed?
    analysis-request-text blanked-text
    make-repaired-request repair-text repaired-copy? repaired-copy-text repaired-copy-cst repaired-copy-map
    ;; analyses
    analysis? analysis-path analysis-text-hash analysis-kind-guessed? analysis-status analysis-failure
    analysis-file-diagnostics analysis-files analysis-absent-files analysis-includes
    analysis-heap-bytes analysis-diagnostics-for analysis-errors analysis-facts analysis-unresolved-labels
    analysis-unknown-records analysis-unpaired-definitions analysis-overlays
    run-status run-status-set
    source-file? source-file-path source-file-hash source-file-stamp source-file-library
    analysis-from-result failed-analysis
    ;; diagnostics
    document-diagnostics import-dropped-unused?
    &bad-analysis make-bad-analysis bad-analysis?)
  (import (chezscheme) (analysis reader) (analysis config) (lsp json)
          (analysis diagnostic) (lsp lint) (analysis text) (analysis project) (lsp facts))

  (define-enumeration run-status (complete failed) run-status-set)

  (define-condition-type &bad-analysis &error make-bad-analysis bad-analysis?)

  (define-record-type source-file
    (nongenerative) (sealed #t)
    (fields path hash stamp library))

  (define-record-type analysis
    (nongenerative) (sealed #t)
    (fields path text-hash kind-guessed? status failure file-diagnostics files absent-files includes heap-bytes
            facts unresolved-labels unknown-records unpaired-definitions overlays))

  (define-record-type (analysis-request make-analysis-request-record analysis-request?)
    (nongenerative) (sealed #t)
    (fields path text cst kind kind-guessed? layout overlays payload))

  (define (analysis-diagnostics-for a path)
    (cond
      [(assoc path (analysis-file-diagnostics a)) => cddr]
      [else '()]))

  (define (analysis-errors a)
    (apply append
      (map (lambda (file)
             (map (lambda (d) (cons (car file) d))
                  (filter (lambda (d) (eq? (diagnostic-severity d) (severity error))) (cddr file))))
           (analysis-file-diagnostics a))))

  (define (form-error? x)
    (if (node? x) (node-has-error? x) (eq? (token-kind x) 'error)))

  ;; One broken form makes a library or a program unreadable to Chez, so
  ;; there is nothing to compile; a script's other forms still are.
  (define make-analysis-request
    (case-lambda
      [(path t c kind kind-guessed? layout) (make-analysis-request path t c kind kind-guessed? layout '())]
      [(path t c kind kind-guessed? layout overlays) (analysis-request-for path t c kind kind-guessed? layout overlays)]))

  (define (analysis-request-for path t c kind kind-guessed? layout overlays)
    (unless (text? t) (assertion-violationf 'make-analysis-request "~s is not a text" t))
    (unless (cst? c) (assertion-violationf 'make-analysis-request "~s is not a CST" c))
    (unless (boolean? kind-guessed?) (assertion-violationf 'make-analysis-request "~s is not a boolean" kind-guessed?))
    (unless (project-layout? layout) (assertion-violationf 'make-analysis-request "~s is not a project layout" layout))
    (unless (and (list? overlays) (for-all (lambda (o) (and (pair? o) (string? (car o)) (text? (cdr o)))) overlays))
      (assertion-violationf 'make-analysis-request "~s is not a list of overlays" overlays))
    (let ([forms (vector->list (cst-top-level-forms c))])
      (and (memq kind '(library program script))
           (or (and (eq? kind 'script) (not (cst-language-line c))) (fx= (vector-length (cst-diagnostics c)) 0))
           (make-analysis-request-record path t c kind kind-guessed? layout overlays
            (list (cons 'path path)
                 (cons 'text (text-string t))
                 (cons 'kind (symbol->string kind))
                 (cons 'overlays (list->vector (map (lambda (o) (vector (car o) (text-string (cdr o)))) overlays)))
                 (cons 'language (language-json path c layout))
                 (cons 'forms
                   (if (cst-language-line c)
                       (vector (whole-text-json t c))
                       (list->vector
                         (map (lambda (f) (form-span-json (top-level-form-node f) (top-level-form-mode f)))
                              (filter (lambda (f) (not (form-error? (top-level-form-node f)))) forms))))))))))

  ;; Only the worker, which runs the language, can tell a language's forms
  ;; apart, so it is given the whole text as one.
  (define (whole-text-json t c)
    (let ([mode (cst-mode-at c 0)])
      (vector 0 (text-length t) (symbol->string (reader-mode-syntax mode)) (symbol->string (reader-mode-fold mode)))))

  (define (language-json path c layout)
    (if (cst-language-line c)
        (list->vector (or (language-file-library-name layout path) '()))
        'null))

  (define-record-type (repaired-copy new-repaired-copy repaired-copy?)
    (nongenerative) (sealed #t)
    (fields text cst map))

  (define (closer-of x)
    (let* ([children (node-children x)] [last (vector-ref children (fx- (vector-length children) 1))])
      (and (fx> (vector-length children) 1) (token? last) (eq? (token-kind last) 'close) last)))

  (define (unclosed-lists c)
    (let loop ([x (cst-root c)] [acc '()])
      (if (node? x)
          (let ([acc (if (and (eq? (node-kind x) 'list) (not (closer-of x))) (cons x acc) acc)])
            (fold-left (lambda (acc child) (loop child acc)) acc (vector->list (node-children x))))
          acc)))

  (define (closer-for x)
    (if (memq (token-subkind (vector-ref (node-children x) 0)) '(bracket record)) "]" ")"))

  ;; A text that does not read is repaired by inserting the closer of each
  ;; unclosed list where the reader's hint places it, the rest at the end,
  ;; and by closing an unterminated string or block comment at the end of
  ;; its line. Each insertion leaves the offsets before it unchanged, and the
  ;; map takes the copy's offsets back to the text's.
  (define (repair-text t c)
    (let* ([s (text-string t)]
           [lists (list-sort (lambda (a b) (fx> (node-start a) (node-start b))) (unclosed-lists c))]
           [hints (list-sort fx< (map diagnostic-start
                                   (filter (lambda (d) (eq? (diagnostic-rule d) 'missing-closer))
                                           (vector->list (cst-diagnostics c)))))]
           [line-start (lambda (offset) (text-line-start t (text-offset-line t offset)))]
           [insertions '()])
      (define (insert! at what) (set! insertions (cons (cons at what) insertions)))
      (let loop ([hints hints] [open lists])
        (cond
          [(null? hints) (for-each (lambda (x) (insert! (string-length s) (closer-for x))) open)]
          [else
           (let ([inner (find (lambda (x) (fx< (node-start x) (car hints))) open)])
             (if inner
                 (begin (insert! (line-start (car hints)) (closer-for inner)) (loop (cdr hints) (remq inner open)))
                 (loop (cdr hints) open)))]))
      (vector-for-each
        (lambda (tok)
          (when (enum-set-member? 'unterminated (token-flags tok))
            (let ([end (text-line-end t (text-offset-line t (token-start tok)))])
              (case (token-kind tok)
                [(string) (insert! end "\"")]
                [(block-comment) (insert! end "|#")]
                [else (void)]))))
        (cst-tokens c))
      (let* ([ordered (list-sort (lambda (a b) (fx< (car a) (car b))) insertions)]
             [copy (let ([out (open-output-string)])
                     (let loop ([at 0] [ins ordered])
                       (if (null? ins)
                           (begin (put-string out (substring s at (string-length s))) (get-output-string out))
                           (begin
                             (put-string out (substring s at (caar ins)))
                             (put-string out (cdar ins))
                             (loop (caar ins) (cdr ins))))))]
             [copy-text (make-text copy)]
             [copy-cst (read-cst copy-text (cst-mode-at c 0))]
             [map (let loop ([ins (reverse ordered)] [shift (apply + (map (lambda (i) (string-length (cdr i))) ordered))]
                             [m identity-offset-map])
                    (if (null? ins)
                        m
                        (let* ([n (string-length (cdar ins))] [shift (fx- shift n)] [at (fx+ (caar ins) shift)])
                          (loop (cdr ins) shift (offset-map-add-edit m (make-text-edit at (fx+ at n) ""))))))])
        (and (pair? ordered) (fx= (vector-length (cst-diagnostics copy-cst)) 0)
             (new-repaired-copy copy-text copy-cst map)))))

  (define (form-span-json x mode)
    (vector (if (node? x) (node-start x) (token-start x))
            (if (node? x) (node-end x) (token-end x))
            (symbol->string (reader-mode-syntax mode))
            (symbol->string (reader-mode-fold mode))))

  ;; A repaired copy is analysed as a script, form by form, with a
  ;; library's import clause as its first form: half-typed code nearly
  ;; always names something not yet bound, which ends a program's or a
  ;; library's expansion but is only a warning in a script, and completion
  ;; needs the bindings around it.
  (define (make-repaired-request path copy kind layout)
    (unless (repaired-copy? copy) (assertion-violationf 'make-repaired-request "~s is not a repaired copy" copy))
    (unless (project-layout? layout) (assertion-violationf 'make-repaired-request "~s is not a project layout" layout))
    (let* ([c (repaired-copy-cst copy)]
           [forms (vector->list (cst-top-level-forms c))]
           [header (and (eq? kind 'library) (pair? forms) (cst-library-header c (top-level-form-node (car forms))))]
           [spans (cond
                    [(cst-language-line c) (list (whole-text-json (repaired-copy-text copy) c))]
                    [header
                     (let ([x (top-level-form-node (car forms))] [mode (top-level-form-mode (car forms))])
                       (map (lambda (d) (form-span-json d mode)) (list-tail (vector->list (node-data x)) 3)))]
                    [else (map (lambda (f) (form-span-json (top-level-form-node f) (top-level-form-mode f))) forms)])])
      (and (memq kind '(library program script))
           (make-analysis-request-record path (repaired-copy-text copy) c (file-kind script) #f layout '()
             (list (cons 'path path)
                   (cons 'text (text-string (repaired-copy-text copy)))
                   (cons 'kind "script")
                   (cons 'language (language-json path c layout))
                   (cons 'forms (list->vector spans)))))))

  (define (bad-analysis fmt . args)
    (raise (condition (make-bad-analysis) (make-who-condition 'analysis-from-result)
             (make-message-condition (apply format fmt args)))))

  (define (field m key ok? what)
    (let ([entry (and (json-object? m) (assq key m))])
      (unless (and entry (ok? (cdr entry))) (bad-analysis "the result's ~a is not ~a" key what))
      (cdr entry)))

  (define (null-or ok?) (lambda (x) (or (eq? x 'null) (ok? x))))
  (define (optional x) (if (eq? x 'null) #f x))
  (define (string-vector? x) (and (vector? x) (for-all string? (vector->list x))))
  (define (offset? x) (and (fixnum? x) (fx>= x 0)))

  (define (rule-severity-of name)
    (let ([r (find-rule name)])
      (unless r (bad-analysis "the result names no rule ~a" name))
      (rule-severity r)))

  (define (read-source-text path hash)
    (guard (c [(i/o-error? c) #f])
      (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
        (let ([t (make-text (decode-source-bytes (if (eof-object? bv) (make-bytevector 0) bv)))])
          (and (string=? (text-hash t) hash) t)))))

  (define (node-of-form c index forms)
    (and index (fx< index (vector-length forms))
         (let ([start (vector-ref (vector-ref forms index) 0)])
           (find (lambda (x) (fx= (if (node? x) (node-start x) (token-start x)) start))
                 (map top-level-form-node (vector->list (cst-top-level-forms c)))))))

  (define (first-token-span x)
    (cond
      [(not x) (values 0 0)]
      [(token? x) (values (token-start x) (token-end x))]
      [(node-head-token x) => (lambda (tok) (values (token-start tok) (token-end tok)))]
      [else (values (node-start x) (fxmin (node-end x) (fx+ (node-start x) 1)))]))

  ;; A file in a language has no import clause, only import forms.
  (define (import-specs-of c kind form)
    (let-values ([(header specs) (cst-file-header c)])
      (cond
        [(and (cst-language-line c) (not header)) (import-form-specs c)]
        [(eq? kind 'library) (if header specs '())]
        [(eq? kind 'program) (if header '() specs)]
        [(and form (cst-import-specs c form)) => values]
        [else '()])))

  (define (import-form-specs c)
    (apply append
      (filter values
        (map (lambda (f) (cst-import-specs c (top-level-form-node f)))
             (vector->list (cst-top-level-forms c))))))

  (define (all-import-specs c kind)
    (case kind
      [(library program) (import-specs-of c kind #f)]
      [else (import-form-specs c)]))

  ;; What a language does without a place of its own is placed at its line.
  (define (form-head-span c form)
    (let ([line (cst-language-line c)])
      (if line (values (token-start line) (token-end line)) (first-token-span form))))

  (define (multi-line? t start end)
    (not (fx= (text-offset-line t start) (text-offset-line t (fxmax start (fx- end 1))))))

  (define (decode-files json)
    (map (lambda (f)
           (unless (and (vector? f) (fx= (vector-length f) 4) (string? (vector-ref f 0))
                        (string? (vector-ref f 1))
                        (or (eq? (vector-ref f 2) 'null)
                            (and (vector? (vector-ref f 2)) (fx= (vector-length (vector-ref f 2)) 7)
                                 (for-all (lambda (x) (and (integer? x) (exact? x))) (vector->list (vector-ref f 2)))))
                        (or (eq? (vector-ref f 3) 'null) (string-vector? (vector-ref f 3))))
             (bad-analysis "a file entry ~s is malformed" f))
           (make-source-file (vector-ref f 0) (vector-ref f 1)
             (and (vector? (vector-ref f 2)) (vector->list (vector-ref f 2)))
             (and (vector? (vector-ref f 3)) (vector->list (vector-ref f 3)))))
         (vector->list (field json 'files vector? "a list"))))

  ;; A warm worker may not search at all, so only a search that tried every
  ;; candidate proves the name was not found.
  (define (not-found? layout absent name)
    (for-all (lambda (p) (member p absent)) (library-candidates layout name)))

  (define (ambiguous-library-diagnostic name files start end)
    (make-diagnostic 'ambiguous-library (severity error) start end
      (format "(~{~a~^ ~}) is supplied by more than one library root, so it is not resolved: ~{~a~^, ~}; choose one with library-directories in .cz, or exclude the others"
        name (map (lambda (f) (format "~a in ~a" (library-file-path f) (library-file-root f))) files))
      (map (lambda (f)
             (make-related (library-file-path f) (library-file-start f) (library-file-end f)
               (format "(~{~a~^ ~}) in the root ~a" name (library-file-root f))))
           files)
      (diagnostic-tag-set)))

  (define (place-conditions json t c path kind request-forms files includes layout absent)
    (let* ([file-vector (list->vector files)]
           [include-texts
            (map (lambda (i)
                   (let ([f (vector-ref file-vector i)])
                     (cons i (read-source-text (source-file-path f) (source-file-hash f)))))
                 includes)]
           [placed (make-eqv-hashtable)]
           [ambiguous (project-layout-ambiguous layout)]
           ;; Chez stops at the first import it cannot resolve, so the
           ;; layout, not its conditions, finds every ambiguous one.
           [ambiguous-specs (filter (lambda (spec) (assoc (import-spec-library-name spec) ambiguous))
                                    (all-import-specs c kind))])
      (define (add! file d) (hashtable-update! placed file (lambda (ds) (cons d ds)) '()))
      (for-each
        (lambda (spec)
          (add! 0 (ambiguous-library-diagnostic (import-spec-library-name spec)
                    (cdr (assoc (import-spec-library-name spec) ambiguous))
                    (node-start* (import-spec-node spec)) (node-end* (import-spec-node spec)))))
        ambiguous-specs)
      (for-each
        (lambda (cond-json)
          (let* ([rule (string->symbol (field cond-json 'rule string? "a string"))]
                 [message (field cond-json 'message (lambda (s) (and (string? s) (fx> (string-length s) 0))) "a message")]
                 [span (optional (field cond-json 'span (null-or (lambda (v) (and (vector? v) (fx= (vector-length v) 3) (for-all offset? (vector->list v))))) "a span"))]
                 [form-index (optional (field cond-json 'form (null-or offset?) "a form index"))]
                 [dependency (optional (field cond-json 'dependency (null-or string-vector?) "a library name"))]
                 [location (optional (field cond-json 'location (null-or string?) "a location"))]
                 [libraries (field cond-json 'libraries (lambda (v) (and (vector? v) (for-all string-vector? (vector->list v)))) "a list of library names")]
                 [form (node-of-form c form-index request-forms)]
                 [file (and (vector? span) (vector-ref span 0))]
                 [sev (rule-severity-of rule)])
            (define (at-form-head)
              (let-values ([(start end) (form-head-span c form)]) (add! 0 (make-diagnostic rule sev start end message '() (diagnostic-tag-set)))))
            (define (at-spec spec text related)
              (add! 0 (make-diagnostic rule (if (eq? sev (severity error)) sev (severity information))
                        (node-start* (import-spec-node spec)) (node-end* (import-spec-node spec))
                        text related (diagnostic-tag-set))))
            (define (spec-named name)
              (let ([matches (filter (lambda (spec) (equal? (import-spec-library-name spec) name))
                                     (import-specs-of c kind form))])
                (and (fx= (length matches) 1) (car matches))))
            (define (spec-span spec)
              (if spec
                  (values (node-start* (import-spec-node spec)) (node-end* (import-spec-node spec)))
                  (form-head-span c form)))
            (define library-names (map vector->list (vector->list libraries)))
            (when (and file (fx>= file (vector-length file-vector)))
              (bad-analysis "a span names file ~a, which the result lacks" file))
            (cond
              [(and (eqv? file 0) (not dependency))
               (let ([start (vector-ref span 1)] [end (vector-ref span 2)])
                 (unless (fx<= end (text-length t)) (bad-analysis "a span ~s lies outside the text" span))
                 (let ([whole (find (lambda (f) (let ([x (top-level-form-node f)])
                                                  (and (node? x) (fx= (node-start x) start) (fx= (node-end x) end))))
                                    (vector->list (cst-top-level-forms c)))])
                   (if (and whole (multi-line? t start end))
                       (let-values ([(s e) (first-token-span (top-level-form-node whole))])
                         (add! 0 (make-diagnostic rule sev s e message
                                   (list (make-related path start end "the whole form")) (diagnostic-tag-set))))
                       (add! 0 (make-diagnostic rule sev start end message '() (diagnostic-tag-set))))))]
              [(and file (not dependency) (assv file include-texts))
               => (lambda (entry)
                    (let ([it (cdr entry)])
                      (if (and it (fx<= (vector-ref span 2) (text-length it)))
                          (add! file (make-diagnostic rule sev (vector-ref span 1) (vector-ref span 2) message '() (diagnostic-tag-set)))
                          ;; The include no longer holds the text the worker
                          ;; read, so the finding cannot be placed in it.
                          (let-values ([(start end) (form-head-span c form)])
                            (add! 0 (make-diagnostic rule sev start end
                                      (format "~a in included file ~a: ~a~a"
                                        (if (eq? sev (severity error)) "error" "warning")
                                        (source-file-path (vector-ref file-vector file)) message
                                        (if (string? location) (format " (at ~a)" location) ""))
                                      '() (diagnostic-tag-set)))))))]
              [(and dependency (exists (lambda (name) (assoc name ambiguous)) library-names))
               => (lambda (entry)
                    (let* ([name (vector->list dependency)] [spec (spec-named name)])
                      (let-values ([(start end) (spec-span spec)])
                        (let ([d (ambiguous-library-diagnostic (car entry) (cdr entry) start end)])
                          (add! 0 (make-diagnostic (diagnostic-rule d) (diagnostic-severity d) start end
                                    (format "error in imported library (~{~a~^ ~}): ~a" name (diagnostic-message d))
                                    (diagnostic-related d) (diagnostic-tags d)))))))]
              [(or dependency file)
               (let* ([name (or (and dependency (vector->list dependency))
                                (source-file-library (vector-ref file-vector file)))]
                      [text (format "~a in imported library ~a: ~a~a"
                              (if (eq? sev (severity error)) "error" "warning")
                              (if name (format "(~{~a~^ ~})" name) (source-file-path (vector-ref file-vector file)))
                              message
                              (if (string? location) (format " (at ~a)" location) ""))]
                      [spec (and name (spec-named name))]
                      [related (let ([path (and file (source-file-path (vector-ref file-vector file)))])
                                 (if (and path (fx> (string-length path) 0) (char=? (string-ref path 0) #\/))
                                     (list (make-related path (vector-ref span 1) (vector-ref span 2) message))
                                     '()))])
                 (if spec
                     (at-spec spec text related)
                     (let-values ([(start end) (form-head-span c form)])
                       (add! 0 (make-diagnostic rule sev start end text related (diagnostic-tag-set))))))]
              [(exists (lambda (name) (assoc name ambiguous)) library-names)
               => (lambda (entry)
                    (unless (exists (lambda (spec) (equal? (import-spec-library-name spec) (car entry))) ambiguous-specs)
                      (let-values ([(start end) (spec-span (spec-named (car entry)))])
                        (add! 0 (ambiguous-library-diagnostic (car entry) (cdr entry) start end)))))]
              [(and (pair? library-names)
                    (let ([specs (filter values (map spec-named library-names))])
                      (and (fx= (length specs) 1) (car specs))))
               => (lambda (spec)
                    (let ([name (import-spec-library-name spec)])
                      (let-values ([(note file) (if (not-found? layout absent name)
                                                    (unresolved-import-note layout name)
                                                    (values #f #f))])
                        (add! 0 (make-diagnostic rule sev (node-start* (import-spec-node spec)) (node-end* (import-spec-node spec))
                                  (if note (string-append message "; " note) message)
                                  (if file
                                      (list (make-related (library-file-path file) (library-file-start file) (library-file-end file)
                                              (format "(~{~a~^ ~}) is defined here" name)))
                                      '())
                                  (diagnostic-tag-set))))))]
              [else (at-form-head)])))
        (vector->list (field json 'conditions vector? "a list")))
      (cons
        (list* path t (reverse (hashtable-ref placed 0 '())))
        (filter values
          (map (lambda (entry)
                 (and (cdr entry)
                      (list* (source-file-path (vector-ref file-vector (car entry))) (cdr entry)
                             (reverse (hashtable-ref placed (car entry) '())))))
               include-texts)))))

  (define (node-start* x) (if (node? x) (node-start x) (token-start x)))
  (define (node-end* x) (if (node? x) (node-end x) (token-end x)))

  ;; The texts of the analysed file and its includes are known, so facts
  ;; about them are checked against their tokens; any other file is known
  ;; only by its hash.
  (define (result-facts json t c path files includes macro)
    (let ([facts (and (json-object? json) (assq 'facts json) (cdr (assq 'facts json)))])
      (and (json-object? facts)
           (let ([mode (cst-mode-at c 0)])
             (decode-facts facts path t c
               (list->vector
                 (map (lambda (f i)
                        (cond
                          [(fx= i 0) (vector path (source-file-hash f) t (lambda () c))]
                          [(memv i includes)
                           (let ([it (read-source-text (source-file-path f) (source-file-hash f))])
                             (vector (source-file-path f) (source-file-hash f) it
                               (and it (let ([cell #f]) (lambda () (or cell (begin (set! cell (read-cst it mode)) cell)))))))]
                          [else (vector (source-file-path f) (source-file-hash f) #f #f)]))
                      files (iota (length files))))
               macro)))))

  (define (count-field json key)
    (let ([v (and (assq key json) (cdr (assq key json)))]) (if (fixnum? v) v 0)))

  (define (analysis-from-result json request macro)
    (unless (analysis-request? request) (assertion-violationf 'analysis-from-result "~s is not an analysis request" request))
    (let* ([t (analysis-request-text request)] [c (analysis-request-cst request)] [path (analysis-request-path request)]
           [kind (analysis-request-kind request)] [layout (analysis-request-layout request)]
           [status (field json 'status (lambda (s) (member s '("complete" "failed"))) "complete or failed")]
           [failure (field json 'failure (null-or string?) "a string")]
           [files (if (string=? status "complete") (decode-files json) '())]
           [includes (map (lambda (i)
                            (unless (and (fixnum? i) (fx> i 0) (fx< i (length files))) (bad-analysis "include ~s is not a file index" i))
                            i)
                          (if (string=? status "complete") (vector->list (field json 'includes vector? "a list")) '()))]
           [absent (vector->list (field json 'absent string-vector? "a list of paths"))]
           [heap (field json 'heapBytes (lambda (x) (and (integer? x) (exact? x) (>= x 0))) "a byte count")])
      (when (string=? status "complete")
        (when (null? files) (bad-analysis "the result names no file"))
        (unless (string=? (source-file-hash (car files)) (text-hash t))
          (bad-analysis "the result is for another text")))
      (make-analysis path (text-hash t) (analysis-request-kind-guessed? request)
        (if (string=? status "complete") (run-status complete) (run-status failed))
        (cond
          [(string? failure) failure]
          [(string=? status "failed") "the worker gave no reason for the failure"]
          [else #f])
        (if (string=? status "complete")
            (place-conditions json t c path kind (cdr (assq 'forms (analysis-request-payload request))) files includes layout absent)
            (list (list path t)))
        files absent
        (map (lambda (i) (source-file-path (list-ref files i))) includes)
        heap
        (and macro (string=? status "complete")
             (guard (c [(bad-facts? c) (bad-analysis "~a" (condition-message c))])
               (result-facts json t c path files includes macro)))
        (count-field json 'unresolvedLabels) (count-field json 'unknownRecords)
        (count-field json 'unpairedDefinitions)
        (map (lambda (o) (cons (car o) (text-hash (cdr o)))) (analysis-request-overlays request)))))

  (define (failed-analysis path t reason)
    (make-analysis path (text-hash t) #f (run-status failed) reason (list (list path t)) '() '() '() 0 #f 0 0 0 '()))

  ;; A failed analysis adds a note saying why, so a file is never silently
  ;; left unchecked.
  ;; Spaces replace the spec, so no offset moves and the facts of the two
  ;; analyses compare position by position.
  (define (import-dropped-unused? original dropped path span)
    (let ([uses (lambda (a)
                  (map (lambda (r) (list (reference-path r) (reference-start r) (reference-end r) (target-identity (reference-target r))))
                       (filter (lambda (r) (not (and (string=? (reference-path r) path)
                                                     (fx<= (car span) (reference-start r) (cdr span)))))
                               (facts-references (analysis-facts a)))))]
          [diagnostics (lambda (a)
                         (apply append
                           (map (lambda (file)
                                  (map (lambda (d) (list (car file) (diagnostic-rule d) (diagnostic-start d) (diagnostic-end d)
                                                         (diagnostic-message d)))
                                       (cddr file)))
                                (analysis-file-diagnostics a))))])
      (and (eq? (analysis-status dropped) (run-status complete)) (analysis-facts dropped) (analysis-facts original)
           (let ([before (diagnostics original)])
             (for-all (lambda (d) (member d before)) (diagnostics dropped)))
           (let ([after (uses dropped)])
             (for-all (lambda (u) (member u after)) (uses original))))))

  (define (blanked-text t span)
    (let ([s (string-copy (text-string t))])
      (do ([i (car span) (fx+ i 1)]) ((fx= i (cdr span))) (unless (memv (string-ref s i) '(#\newline #\return)) (string-set! s i #\space)))
      (make-text s)))

  (define document-diagnostics
    (case-lambda
      [(c compiler-diagnostics analysis-failure config path)
       (document-diagnostics c compiler-diagnostics analysis-failure config path #f #f #f)]
      [(c compiler-diagnostics analysis-failure config path facts kind drops)
       (diagnostics-of c compiler-diagnostics analysis-failure config path facts kind drops)]))

  (define (diagnostics-of c compiler-diagnostics analysis-failure config path facts kind drops)
    (let* ([reads? (fx= (vector-length (cst-diagnostics c)) 0)]
           [compiled? (and reads? (not analysis-failure))]
           [findings (lint-findings
                       (make-lint-input path c (if compiled? compiler-diagnostics '())
                         (cond
                           [(and compiled? facts) (fact-source-set reader compiler expansion)]
                           [compiled? (fact-source-set reader compiler)]
                           [else (fact-source-set reader)])
                         config (and compiled? facts) kind drops))])
      (if (and reads? analysis-failure)
          (cons (make-diagnostic 'analysis-failed (severity information) 0 0
                  (format "Chez could not check this file: ~a" analysis-failure) '() (diagnostic-tag-set))
                findings)
          findings))))
