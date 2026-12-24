(library (lsp code-actions)
  (export ambiguous-library-actions make-config-file)
  (import (chezscheme) (analysis text) (analysis reader) (analysis path) (analysis project) (analysis config)
          (lsp protocol) (lsp state))

  ;; An edit to an open file names the buffer's version, and its offsets are
  ;; the buffer's, which can differ from the file on disk; a file that does
  ;; not exist has no text.
  (define-record-type config-file
    (nongenerative) (sealed #t)
    (fields path uri version text))

  (define (span-of x) (if (token? x) (values (token-start x) (token-end x)) (values (node-start x) (node-end x))))

  (define (import-specs c)
    (apply append
      (map (lambda (f)
             (let ([x (top-level-form-node f)])
               (cond
                 [(cst-library-header c x) => library-header-imports]
                 [(cst-import-specs c x) => values]
                 [else '()])))
           (vector->list (cst-top-level-forms c)))))

  (define (relative root dir)
    (or (path-relative-to dir root) dir))

  (define (quoted s) (format "~s" s))

  (define (head-name c x)
    (and (node? x) (node-head-token x) (symbol-token-name c (node-head-token x))))

  ;; An entry that already exists gets the new glob inside it, because a
  ;; second (exclude …) in the file would be a configuration error.
  (define (exclude-edit text glob)
    (let* ([c (read-cst text (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold)))]
           [existing (find (lambda (x) (and (equal? (head-name c x) "exclude") (not (node-has-error? x))))
                           (map top-level-form-node (vector->list (cst-top-level-forms c))))])
      (if existing
          (let ([at (fx- (node-end existing) 1)]) (values at at (string-append " " (quoted glob))))
          (values 0 0 (format "(exclude ~a)\n" (quoted glob))))))

  (define (workspace-edit file start end new-text encoding capabilities)
    (let* ([text (or (config-file-text file) (make-text ""))]
           [edit (list (cons 'range (span->json-range text encoding start end)) (cons 'newText new-text))])
      (cond
        [(client-document-changes? capabilities)
         (and (or (config-file-text file) (client-creates-files? capabilities))
              (list (cons 'documentChanges
                      (list->vector
                        (append
                          (if (config-file-text file)
                              '()
                              (list (list (cons 'kind "create") (cons 'uri (config-file-uri file))
                                          (cons 'options (list (cons 'ignoreIfExists #t))))))
                          (list (list (cons 'textDocument
                                        (list (cons 'uri (config-file-uri file))
                                              (cons 'version (or (config-file-version file) 'null))))
                                      (cons 'edits (vector edit)))))))))]
        [(config-file-text file)
         (list (cons 'changes (list (cons (string->symbol (config-file-uri file)) (vector edit)))))]
        [else #f])))

  (define (overlaps? start end s e) (and (fx<= start e) (fx<= s end)))

  ;; Writing library-directories makes the layout explicit, after which
  ;; Chez's own first-match order applies; the chosen root comes first and
  ;; every other inferred root follows, so no import that resolved before
  ;; stops resolving. Excluding a root keeps inference for later files. A
  ;; .cz whose command failed has the entry already, and it may appear once.
  (define (ambiguous-library-actions doc start end file context-diagnostics encoding capabilities)
    (let ([layout (document-layout doc)] [c (document-cst doc)] [t (document-text doc)])
      (if (not (and layout (client-code-action-literals? capabilities)))
          '()
          (let ([root (project-layout-root layout)] [ambiguous (project-layout-ambiguous layout)])
            (apply append
              (map (lambda (spec)
                     (let-values ([(s e) (span-of (import-spec-node spec))])
                       (let ([entry (assoc (import-spec-library-name spec) ambiguous)])
                         (if (not (and entry (overlaps? start end s e)))
                             '()
                             (let* ([name (car entry)] [files (cdr entry)]
                                    [roots (let loop ([fs files] [acc '()])
                                             (cond
                                               [(null? fs) (reverse acc)]
                                               [(member (library-file-root (car fs)) acc) (loop (cdr fs) acc)]
                                               [else (loop (cdr fs) (cons (library-file-root (car fs)) acc))]))]
                                    [diagnostics (list->vector
                                                   (filter (lambda (d)
                                                             (guard (x [(invalid-params? x) #f])
                                                               (and (equal? (json-ref d 'code #f) "ambiguous-library")
                                                                    (let-values ([(ds de) (json-range->span t encoding (json-ref d 'range))])
                                                                      (overlaps? ds de s e)))))
                                                           context-diagnostics))])
                               (define (action title edit)
                                 (and edit
                                      (list (cons 'title title) (cons 'kind "quickfix")
                                            (cons 'diagnostics diagnostics) (cons 'edit edit))))
                               (filter values
                                 (append
                                   (map (lambda (chosen)
                                          (let ([order (cons chosen (remove chosen (project-layout-library-directories layout)))])
                                            (action
                                              (format "Use ~a for (~{~a~^ ~}): write library-directories to .cz"
                                                (relative root chosen) name)
                                              (workspace-edit file 0 0
                                                (format "(library-directories~{ ~a~})\n"
                                                  (map (lambda (dir) (quoted (relative root dir))) order))
                                                encoding capabilities))))
                                        (if (config-library-directories (project-layout-config layout)) '() roots))
                                   (map (lambda (excluded)
                                          (and (not (string=? (relative root excluded) "."))
                                               (let-values ([(edit-start edit-end new-text)
                                                             (exclude-edit (or (config-file-text file) (make-text ""))
                                                               (string-append (relative root excluded) "/**"))])
                                                 (action (format "Exclude ~a from library inference" (relative root excluded))
                                                   (workspace-edit file edit-start edit-end new-text encoding capabilities)))))
                                        roots))))))))
                   (import-specs c))))))))
