(library (lsp rename)
  (export
    prepare-rename rename-plan
    rename-plan? rename-plan-pairs rename-plan-config rename-plan-layout rename-plan-versions
    rename-plan-disk-texts
    rename-verdict rename-edit)
  (import (chezscheme) (analysis text) (analysis reader) (lsp facts) (analysis path)
          (analysis config) (lsp analysis) (analysis document) (lsp canonical)
          (lsp index) (lsp protocol) (lsp state) (lsp located)
          (lsp references) (lsp scheduler))

  (define (refuse who fmt . args)
    (raise (condition (make-request-failed) (make-who-condition who)
             (make-message-condition (apply format fmt args)))))

  (define-record-type affected
    (nongenerative) (sealed #t)
    (fields path uri version text cst edits errors uses accounted aliases reach))

  (define-record-type verification-file
    (nongenerative) (sealed #t)
    (fields affected before after))

  ;; The edits apply only to the texts the plan read: the open documents
  ;; at these versions and the closed files with these text hashes.
  ;; A library whose run-time code quotes syntax lends it to its importers'
  ;; macros, which compare it with their own identifiers, so its importers
  ;; are verified too; syntax-importers is the refusal to give when they
  ;; cannot be.
  (define-record-type (plan make-rename-plan rename-plan?)
    (nongenerative) (sealed #t)
    (fields (immutable old-name rename-plan-old-name) (immutable new-name rename-plan-new-name)
            (immutable rename rename-plan-rename) (immutable files rename-plan-files)
            (immutable syntax-importers rename-plan-syntax-importers) (immutable after-texts rename-plan-after-texts)
            (immutable config rename-plan-config) (immutable layout rename-plan-layout)
            (immutable versions rename-plan-versions) (immutable disk-texts rename-plan-disk-texts)
            (immutable before-hashes rename-plan-before-hashes) (immutable after-hashes rename-plan-after-hashes)))

  (define (identity-of t)
    (if (local-target? t)
        (list 'local (local-target-path t) (local-target-start t) (local-target-name t))
        (target-identity t)))

  (define-record-type use
    (nongenerative) (sealed #t)
    (fields path start end identity))

  (define (facts-uses f)
    (append
      (map (lambda (r) (make-use (reference-path r) (reference-start r) (reference-end r) (identity-of (reference-target r))))
           (facts-references f))
      (map (lambda (a) (make-use (assignment-path a) (assignment-target-start a) (assignment-target-end a)
                         (identity-of (assignment-target a))))
           (filter assignment-target-start (facts-assignments f)))))

  (define (summary-uses s)
    (map (lambda (r) (make-use (file-summary-path s) (summary-reference-start r) (summary-reference-end r)
                       (identity-of (summary-reference-target r))))
         (file-summary-references s)))

  (define (errors-of a)
    (map (lambda (e) (diagnostic->summary-error (car e) (cdr e))) (analysis-errors a)))

  (define (symbol-token-at c start end)
    (let ([tok (cst-token-at c start)])
      (and tok (fx= (token-start tok) start) (fx= (token-end tok) end)
           (memq (token-kind tok) '(symbol gensym primitive)) tok)))

  (define (line-of t offset) (fx+ 1 (text-offset-line t offset)))

  (define (refuse-modified)
    (raise (condition (make-content-modified) (make-who-condition 'rename)
             (make-message-condition "a file the rename edits or reads has changed"))))

  (define (where a offset) (format "~a:~a" (affected-path a) (line-of (affected-text a) offset)))

  (define (error-place e text-of)
    (let* ([path (summary-error-path e)] [t (text-of path)])
      (if (and t (summary-error-start e) (fx<= (summary-error-start e) (text-length t)))
          (format "~a:~a" path (line-of t (summary-error-start e)))
          path)))

  ;; An error stops the expansion of its unit, so the code after it is
  ;; missing from the analyses before and after the edits alike and a
  ;; change to what it refers to would go unseen. A script's top-level form
  ;; is a unit of its own, so for a binding no other form can refer to,
  ;; only the errors in its form matter.
  (define (in-reach? file e)
    (let ([reach (affected-reach file)])
      (or (eq? reach 'all)
          (not (string=? (summary-error-path e) (affected-path file)))
          (not (summary-error-start e))
          (fx<= (car reach) (summary-error-start e) (cdr reach)))))

  (define (refuse-error file e text-of)
    (refuse 'rename "~a has an error at ~a: ~a; it hides what the code after it refers to, so renaming is refused until it is fixed, or until ~a is added to `exclude` in `.chez-tools`"
      (affected-path file) (error-place e text-of) (summary-error-message e) (affected-path file)))

  (define (check-no-errors! file)
    (let ([e (find (lambda (e) (in-reach? file e)) (affected-errors file))])
      (when e
        (refuse-error file e
          (lambda (path) (if (string=? path (affected-path file)) (affected-text file) (read-disk-text path)))))))

  ;; The names rename specs give the binding in a file that imports its
  ;; library: a use spelled so keeps working when the spec's old name is
  ;; edited.
  (define (rename-import-names c old-name imports-defining?)
    (let-values ([(header specs) (cst-file-header c)])
      (apply append
        (map (lambda (spec)
               (if (imports-defining? spec)
                   (map (lambda (p) (symbol-token-name c (cdr p)))
                        (filter (lambda (p) (string=? (symbol-token-name c (car p)) old-name)) (import-spec-renames spec)))
                   '()))
             specs))))

  (define (header-tokens c old-name defining? imports-defining?)
    (let-values ([(header specs) (cst-file-header c)])
      (filter (lambda (tok) (and (token? tok) (eq? (token-kind tok) 'symbol) (string=? (symbol-token-name c tok) old-name)))
        (append
          (if (and defining? header) (map export-spec-internal (library-header-exports header)) '())
          (apply append (map (lambda (spec) (if (imports-defining? spec) (import-spec-listed-names spec) '())) specs))))))

  (define (token-span tok) (cons (token-start tok) (token-end tok)))

  (define (distinct-spans spans)
    (let loop ([spans (list-sort (lambda (a b) (fx< (car a) (car b))) spans)] [acc '()])
      (cond
        [(null? spans) (reverse acc)]
        [(and (pair? acc) (fx= (caar acc) (caar spans))) (loop (cdr spans) acc)]
        [else (loop (cdr spans) (cons (car spans) acc))])))

  (define (target-of entry tok)
    (let ([targets (cursor-targets entry tok)])
      (and (pair? targets) targets)))

  (define (binder-token-start t)
    (cond [(binder? t) (binder-start t)] [(keyword-binder? t) (keyword-binder-start t)] [else (definition-key-start t)]))

  (define (generated? t)
    (cond
      [(binder? t) (not (binder-start t))]
      [(keyword-binder? t) (not (keyword-binder-start t))]
      [else (or (definition-key-generated? t) (not (definition-key-start t)))]))

  (define (within? path roots) (exists (lambda (r) (path-relative-to path r)) roots))

  (define (current-analysis? entry)
    (let ([a (snapshot-entry-good-analysis entry)] [doc (snapshot-entry-document entry)])
      (and a (analysis-facts a) (string=? (analysis-text-hash a) (text-hash (document-text doc))))))

  ;; A file that is not open has only its index summary, which a rename
  ;; cannot verify against.
  (define (renameable who snap entry offset)
    (let* ([doc (snapshot-entry-document entry)] [c (document-cst doc)] [tok (cursor-symbol-token c offset)]
           [targets (and tok (snapshot-entry-good-analysis entry) (target-of entry tok))])
      (cond
        [(not targets)
         (if (and tok (refuse-macro-navigation? snap entry c tok))
             (refuse who "~a" (snapshot-macro-refusal snap))
             (values tok #f))]
        [else
         (let ([t (car targets)] [name (target-name (car targets))])
           (cond
             [(pair? (cdr targets)) (refuse who "`~a` is defined several times by one macro use" name)]
             [(generated? t) (refuse who "`~a` is bound by a macro, not in the source" name)]
             [(and (or (binder? t) (keyword-binder? t))
                   (let ([f (analysis-facts (snapshot-entry-good-analysis entry))] [start (binder-token-start t)]
                         [path (binder-path* t)])
                     (fx> (fx+ (length (filter (lambda (b) (and (eqv? (binder-start b) start) (string=? (binder-path b) path)))
                                               (facts-binders f)))
                               (length (filter (lambda (b) (and (eqv? (keyword-binder-start b) start)
                                                                (string=? (keyword-binder-path b) path)))
                                               (facts-keyword-binders f))))
                          1)))
              (refuse who "`~a` is defined several times by one macro use" name)]
             [(not (current-analysis? entry)) (refuse who "the analysis of this file is not current; try again in a moment")]
             [else (values tok t)]))])))

  (define (binder-path* t) (if (binder? t) (binder-path t) (keyword-binder-path t)))

  (define (prepare-rename snap uri offset)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          'null
          (let-values ([(tok t) (renameable 'prepare-rename snap entry offset)])
            (if (not t)
                'null
                (let ([doc (snapshot-entry-document entry)])
                  (list (cons 'range (span->json-range (document-text doc) (snapshot-encoding snap) (token-start tok) (token-end tok)))
                        (cons 'placeholder (symbol-token-name (document-cst doc) tok)))))))))

  (define (check-new-name! file new-name)
    (for-each
      (lambda (span)
        (let* ([mode (cst-mode-at (affected-cst file) (car span))]
               [c (read-cst (make-text new-name) mode)]
               [tokens (filter (lambda (tok) (not (memq (token-kind tok) '(whitespace)))) (vector->list (cst-tokens c)))])
          (unless (and (fx= (length tokens) 1) (eq? (token-kind (car tokens)) 'symbol)
                       (fx= (vector-length (cst-diagnostics c)) 0)
                       (string=? (symbol-token-name c (car tokens)) new-name))
            (refuse 'rename "`~a` is not an identifier in ~a mode at ~a" new-name
              (reader-mode-syntax mode) (where file (car span))))))
      (affected-edits file)))

  ;; A token the expander did not resolve may still be one a macro reads,
  ;; such as a literal it compares by binding, and the rename would leave it
  ;; unedited.
  (define (check-accounted! file name accounted range)
    (let ([c (affected-cst file)] [edits (map car (affected-edits file))])
      (vector-for-each
        (lambda (tok)
          (when (and (memq (token-kind tok) '(symbol gensym)) (string=? (symbol-token-name c tok) name)
                     (fx<= (car range) (token-start tok)) (fx<= (token-end tok) (cdr range))
                     (not (memv (token-start tok) edits))
                     (not (hashtable-contains? accounted (token-start tok)))
                     (not (cst-quoted-data? c tok)))
            (refuse 'rename "`~a` at ~a is not resolved by the expander (macro template, quoted data in a form the server cannot classify, or a form that failed to expand)"
              name (where file (token-start tok)))))
        (cst-tokens c))))

  (define (accounted-of-facts f path)
    (let ([t (make-eqv-hashtable)])
      (vector-for-each
        (lambda (start)
          (when (exists (lambda (x) (string=? path (cond [(binder? x) (binder-path x)] [(keyword-binder? x) (keyword-binder-path x)]
                                                          [(reference? x) (reference-path x)] [(assignment? x) (assignment-path x)]
                                                          [else ""])))
                        (hashtable-ref (facts-at f) start '()))
            (hashtable-set! t start #t)))
        (hashtable-keys (facts-at f)))
      t))

  (define (accounted-of-summary s)
    (let ([t (make-eqv-hashtable)])
      (for-each (lambda (span) (hashtable-set! t (car span) #t)) (file-summary-accounted s))
      (for-each (lambda (r) (hashtable-set! t (summary-reference-start r) #t)) (file-summary-references s))
      t))

  ;; A use spelled otherwise reaches the binding through an alias, which
  ;; the rename would not change.
  (define (check-spelling! file uses old-name aliases)
    (for-each
      (lambda (span)
        (let ([tok (symbol-token-at (affected-cst file) (car span) (cdr span))])
          (unless (and tok (or (string=? (symbol-token-name (affected-cst file) tok) old-name)
                               (member (symbol-token-name (affected-cst file) tok) aliases)))
            (refuse 'rename "`~a` is used through an import alias at ~a" old-name (where file (car span))))))
      uses))

  (define (spelled? c old-name)
    (lambda (u)
      (let ([tok (symbol-token-at c (use-start u) (use-end u))])
        (and tok (string=? (symbol-token-name c tok) old-name)))))

  (define (use-span u) (cons (use-start u) (use-end u)))

  ;; Edits are made only in the files a verification analyses, and an
  ;; included file is analysed only as part of each file that includes it.
  (define (check-not-included! file-path uses identity old-name)
    (let ([elsewhere (find (lambda (u) (and (equal? (use-identity u) identity) (not (string=? (use-path u) file-path)))) uses)])
      (when elsewhere
        (refuse 'rename "`~a` is used in ~a, which ~a includes" old-name (use-path elsewhere) file-path))))

  (define (includer-of snap path)
    (or (exists (lambda (e)
                  (let ([a (snapshot-entry-good-analysis e)])
                    (and a (member path (analysis-includes a)) (analysis-path a))))
                (snapshot-entries-list snap))
        (let ([view (snapshot-index snap)])
          (find (lambda (p) (let ([s (index-view-summary view p)]) (and s (member path (file-summary-includes s)))))
                (index-view-files view)))))

  (define (open-entry snap path)
    (find (lambda (e) (equal? (document-path (snapshot-entry-document e)) path)) (snapshot-entries-list snap)))

  (define (affected-file snap path identity old-name defining? imports-defining? config reach cancelled?)
    (cancelled?)
    (let ([entry (open-entry snap path)])
      (if entry
          (let* ([doc (snapshot-entry-document entry)] [a (snapshot-entry-good-analysis entry)] [f (analysis-facts a)]
                 [c (document-cst doc)]
                 [originals (facts-uses f)]
                 [uses (filter (lambda (u) (and (string=? (use-path u) path) (equal? (use-identity u) identity))) originals)]
                 [binders (filter (lambda (b) (and (equal? (identity-of b) identity) (binder-start b) (string=? (binder-path b) path)))
                                  (facts-binders f))]
                 [keyword-binders (filter (lambda (b) (and (equal? (identity-of b) identity) (keyword-binder-start b)
                                                           (string=? (keyword-binder-path b) path)))
                                          (facts-keyword-binders f))])
            (check-not-included! path originals identity old-name)
            (make-affected path (document-uri doc) (document-version doc) (document-text doc) c
                (distinct-spans
                  (append (map use-span (filter (spelled? c old-name) uses))
                          (map (lambda (b) (cons (binder-start b) (binder-end b))) binders)
                          (map (lambda (b) (cons (keyword-binder-start b) (keyword-binder-end b))) keyword-binders)
                          (map token-span (header-tokens c old-name defining? imports-defining?))))
                (errors-of a)
                (map use-span uses)
                (accounted-of-facts f path)
                (rename-import-names c old-name imports-defining?)
                reach))
          (let* ([view (snapshot-index snap)]
                 [s (index-view-summary view path)]
                 [t (read-disk-text path)])
            (unless (and s t (string=? (text-hash t) (file-summary-hash s)) (eq? (file-summary-status s) 'complete))
              (refuse 'rename "not every file that may use `~a` has been analysed yet" old-name))
            (check-not-included! path
              (apply append
                (map (lambda (p) (let ([i (index-view-summary view p)]) (if i (summary-uses i) '())))
                     (file-summary-includes s)))
              identity old-name)
            (let* ([c (read-document config path t)]
                   [originals (summary-uses s)]
                   [uses (filter (lambda (u) (equal? (use-identity u) identity)) originals)]
                   [definitions (filter (lambda (d) (and (summary-definition-key d) (not (summary-definition-generated? d))
                                                         (equal? (identity-of (summary-definition-key d)) identity)))
                                        (file-summary-definitions s))])
              (make-affected path (path->uri path) #f t c
                  (distinct-spans
                    (append (map use-span (filter (spelled? c old-name) uses))
                            (map (lambda (d) (cons (summary-definition-start d) (summary-definition-end d))) definitions)
                            (map token-span (header-tokens c old-name defining? imports-defining?))))
                  (file-summary-errors s)
                  (map use-span uses)
                  (accounted-of-summary s)
                  (rename-import-names c old-name imports-defining?)
                  reach))))))

  (define (edited-text file new-name)
    (let ([s (text-string (affected-text file))] [out (open-output-string)])
      (let loop ([at 0] [edits (affected-edits file)])
        (if (null? edits)
            (begin (put-string out (substring s at (string-length s))) (make-text (get-output-string out)))
            (begin
              (put-string out (substring s at (caar edits)))
              (put-string out new-name)
              (loop (cdar edits) (cdr edits)))))))

  ;; Libraries come before the files that import them, so a library the
  ;; run compiles as a document is installed before an importer needs it.
  (define (dependency-order view paths)
    (let ([visited (make-hashtable string-hash string=?)] [order '()])
      (let visit ([ps paths])
        (for-each
          (lambda (p)
            (unless (hashtable-contains? visited p)
              (hashtable-set! visited p #t)
              (let ([s (index-view-summary view p)])
                (when s (visit (filter (lambda (q) (member q paths)) (filter values (map cdr (file-summary-imports s)))))))
              (set! order (cons p order))))
          ps))
      (reverse order)))

  (define (top-level-form-span c offset)
    (let ([forms (cst-top-level-forms c)])
      (let loop ([i 0])
        (and (fx< i (vector-length forms))
             (let* ([x (top-level-form-node (vector-ref forms i))]
                    [start (if (node? x) (node-start x) (token-start x))]
                    [end (if (node? x) (node-end x) (token-end x))])
               (if (fx<= start offset end) (cons start end) (loop (fx+ i 1))))))))

  (define (check-analysed! snap config old-name paths)
    (for-each
      (lambda (p)
        (unless (path-relative-to p (config-root config))
          (refuse 'rename "`~a` is used in ~a, which belongs to another project" old-name p))
        (let ([other (open-entry snap p)])
          (when (and other (not (current-analysis? other)))
            (refuse 'rename "not every file that may use `~a` has been analysed yet" old-name))))
      paths))

  (define (importers-of snap view roots config path old-name)
    (unless (and (within? path roots) (index-view-complete? view))
      (refuse 'rename "not every file that may use `~a` has been analysed yet" old-name))
    (let ([importers (filter (lambda (p) (not (string=? p path))) (index-view-importers view path))])
      (check-analysed! snap config old-name importers)
      importers))

  (define (top-level-definition-names f path)
    (map definition-key-name
      (filter (lambda (k) (and k (not (definition-key-library k)) (string=? (definition-key-path k) path)))
        (append (map binder-key (facts-binders f)) (map keyword-binder-key (facts-keyword-binders f))))))

  ;; Chez runs a file headed by (import ...) as a script or as a program by
  ;; its command line, and a program may not define a name it imports, so
  ;; the rename would break the file under --program while every other
  ;; check passes for the script it is analysed as. A script's environment
  ;; names include its own definitions; a file that already defines a name
  ;; it imports cannot run as a program, so those names are left out.
  (define (imported-by-guessed-script? entry path new-name)
    (let ([a (and entry (snapshot-entry-good-analysis entry))])
      (and a (analysis-kind-guessed? a) (analysis-facts a)
           (let ([f (analysis-facts a)])
             (and (exists (lambda (e) (string=? (environment-name-name e) new-name)) (facts-environment-names f))
                  (not (member new-name (top-level-definition-names f path))))))))

  (define (verification-request file texts read-overlays config layout)
    (let* ([path (affected-path file)] [t (cdr (assoc path texts))] [c (read-document config path t)])
      (or (make-analysis-request path t c (file-kind-of config path c '()) (file-kind-guessed? config path c '()) layout
            (append (filter (lambda (o) (not (string=? (car o) path))) texts) read-overlays))
          (refuse 'rename "renaming would leave ~a unreadable" path))))

  (define (rename-plan snap uri offset new-name cancelled?)
    (let ([entry (snapshot-entry-for snap uri)])
      (if (not entry)
          (refuse 'rename "no variable or macro here")
          (let-values ([(tok t) (renameable 'rename snap entry offset)])
            (unless t (refuse 'rename "no variable or macro here"))
            (let* ([doc (snapshot-entry-document entry)] [config (document-config doc)] [layout (document-layout doc)]
                   [old-name (target-name t)]
                   [identity (identity-of t)]
                   [key (target-key t)]
                   [path (if key (definition-key-path key) (binder-path* t))]
                   [view (snapshot-index snap)]
                   [roots (snapshot-roots snap)])
              (cond
                [(string=? new-name old-name) 'null]
                [(not (and config layout)) (refuse 'rename "the analysis of this file is not current; try again in a moment")]
                [(not (string=? (symbol-token-name (document-cst doc) tok) old-name))
                 (refuse 'rename "`~a` is imported as `~a` at ~a; rename it at its definition" old-name
                   (symbol-token-name (document-cst doc) tok) (alias-place doc key tok))]
                [(not (or (string=? path (document-path doc)) (within? path roots)))
                 (refuse 'rename "`~a` is defined outside the workspace" old-name)]
                [(includer-of snap path)
                 => (lambda (includer) (refuse 'rename "`~a` is defined in ~a, which ~a includes" old-name path includer))]
                [(and (not key) (not (string=? path (document-path doc))))
                 (refuse 'rename "`~a` is bound in ~a, which is analysed only through the file that includes it" old-name path)]
                [(and key (not (definition-key-library key)) (imported-by-guessed-script? (open-entry snap path) path new-name))
                 (refuse 'rename "`~a` is imported by ~a; renaming a definition to it breaks ~a if it is run with `--program`; set its `file-kind` to `script` in `.chez-tools` to allow it"
                   new-name path path)]
                [else
                 (let* ([f (analysis-facts (snapshot-entry-good-analysis entry))]
                        [local-of-library? (and (not key) (facts-library-name f) #t)]
                        ;; A session without the patched expander cannot
                        ;; tell a binding a macro makes, so it treats every
                        ;; binding of a library as one.
                        [macro-binder? (or (and (binder? t) (binder-macro? t))
                                           (and local-of-library? (eq? (facts-macro-navigation f) (macro-navigation stock))))]
                        [reach (if (and (not key) (binder? t) (not macro-binder?)
                                        (eq? (file-kind-of config path (document-cst doc) '()) (file-kind script)))
                                   (or (top-level-form-span (document-cst doc) (binder-start t)) 'all)
                                   'all)]
                        [importers (if (or (and key (definition-key-library key)) (and local-of-library? macro-binder?))
                                       (importers-of snap view roots config path old-name)
                                       '())]
                        [paths (cons path importers)]
                        [imports-defining?
                         (lambda (spec)
                           (and key (definition-key-library key)
                                (equal? (import-spec-library-name spec) (map symbol->string (definition-key-library key)))))]
                        [affected (lambda (p reach)
                                    (affected-file snap p identity old-name (string=? p path) imports-defining? config reach cancelled?))])
                   (check-analysed! snap config old-name (list path))
                   (let ([files (map (lambda (p) (affected p (if (string=? p path) reach 'all))) paths)]
                         ;; Whether the library's run-time code quotes syntax
                         ;; is known only once it is verified.
                         [syntax-importers
                          (if (and local-of-library? (not macro-binder?))
                              (guard (c [(request-failed? c) (condition-message c)])
                                (map (lambda (p) (affected p 'all)) (importers-of snap view roots config path old-name)))
                              '())])
                     (when (fx= (length (affected-edits (car files))) 0)
                       (refuse 'rename "no variable or macro here"))
                     (for-each check-no-errors! files)
                     (for-each
                       (lambda (file)
                         (check-spelling! file (affected-uses file) old-name (affected-aliases file))
                         (check-accounted! file old-name (affected-accounted file)
                           (or (and (not key) (binder? t) (binder-scope-start t) (binder-scope-end t)
                                    (fx<= (binder-scope-start t) (binder-start t) (binder-end t) (binder-scope-end t))
                                    (cons (binder-scope-start t) (binder-scope-end t)))
                               (cons 0 (text-length (affected-text file)))))
                         (check-new-name! file new-name))
                       files)
                     (let* ([all (append files (if (list? syntax-importers) syntax-importers '()))]
                            [order (lambda (fs)
                                     (map (lambda (p) (find (lambda (f) (string=? (affected-path f) p)) fs))
                                          (dependency-order view (map affected-path fs))))]
                            [before-texts (map (lambda (f) (cons (affected-path f) (affected-text f))) all)]
                            [after-texts (map (lambda (f) (cons (affected-path f) (edited-text f new-name))) all)]
                            [read-documents (filter (lambda (d) (and (document-path d) (not (assoc (document-path d) before-texts))))
                                                    (snapshot-open-documents snap))]
                            [read-overlays (map (lambda (d) (cons (document-path d) (document-text d))) read-documents)]
                            [verification-files
                             (lambda (fs)
                               (map (lambda (f)
                                      (cancelled?)
                                      (make-verification-file f
                                        (verification-request f before-texts read-overlays config layout)
                                        (verification-request f after-texts read-overlays config layout)))
                                    (order fs)))]
                            [hashes (lambda (texts) (map (lambda (o) (cons (car o) (text-hash (cdr o)))) (append texts read-overlays)))])
                       (make-rename-plan old-name new-name
                         (if key
                             (vector (let ([lib (definition-key-library key)]) (if lib (list->vector (map symbol->string lib)) 'null))
                                     old-name new-name)
                             'null)
                         (verification-files files)
                         (if (list? syntax-importers) (verification-files syntax-importers) syntax-importers)
                         after-texts config layout
                         (append
                           (filter values (map (lambda (f) (and (affected-version f) (cons (affected-uri f) (affected-version f)))) all))
                           (map (lambda (d) (cons (document-uri d) (document-version d))) read-documents))
                         (filter values
                           (map (lambda (f) (and (not (affected-version f)) (cons (affected-uri f) (text-hash (affected-text f))))) all))
                         (hashes before-texts) (hashes after-texts)))))]))))))

  (define (alias-place doc key tok)
    (let*-values ([(c) (document-cst doc)] [(alias) (symbol-token-name c tok)] [(header specs) (cst-file-header c)])
      (format "~a:~a" (document-path doc)
        (line-of (document-text doc)
          (or (exists (lambda (spec)
                        (exists (lambda (p) (and (string=? (symbol-token-name c (cdr p)) alias) (token-start (cdr p))))
                                (import-spec-renames spec)))
                      specs)
              (let ([spec (and key (definition-key-library key)
                               (find (lambda (spec) (equal? (import-spec-library-name spec)
                                                            (map symbol->string (definition-key-library key))))
                                     specs))])
                (and spec (node-start (import-spec-node spec))))
              (token-start tok))))))

  ;; The position of a difference is after the edit, in the text
  ;; verification read.
  (define (after-text plan path)
    (cond
      [(assoc path (rename-plan-after-texts plan)) => cdr]
      [else (read-disk-text path)]))

  (define (near plan position)
    (let ([t (and position (after-text plan (car position)))])
      (if (and t (fx<= (cdr position) (text-length t)))
          (format " near ~a:~a" (car position) (line-of t (cdr position)))
          "")))

  (define (verification-pairs plan files)
    (let ([edits (map (lambda (o)
                        (let ([f (verification-file-affected (find (lambda (f) (string=? (affected-path (verification-file-affected f)) (car o)))
                                                                  (append (rename-plan-files plan) (rename-plan-syntax-files plan))))])
                          (cons (car o)
                                (map (lambda (span) (list (car span) (fx- (cdr span) (car span)) (string-length (rename-plan-new-name plan))))
                                     (affected-edits f)))))
                      (rename-plan-after-texts plan))])
      (map (lambda (f)
             (make-verification-pair (affected-path (verification-file-affected f))
               (verification-file-before f) (verification-file-after f) (rename-plan-rename plan)
               (make-canonical-comparison (rename-plan-old-name plan) (rename-plan-new-name plan) edits)))
           files)))

  (define (rename-plan-pairs plan) (verification-pairs plan (rename-plan-files plan)))

  (define (rename-plan-syntax-files plan)
    (let ([importers (rename-plan-syntax-importers plan)]) (if (list? importers) importers '())))

  ;; Verification read from disk every file not given to it as a text, and
  ;; searched for libraries where none was; the answer holds only while
  ;; those files are as it found them. An included file is read from disk
  ;; even when it is given as a text, so its unsaved text is not what was
  ;; verified.
  (define (check-read-files! a hashes)
    (when a
      (for-each
        (lambda (f)
          (let ([given (assoc (source-file-path f) hashes)])
            (if given
                (unless (string=? (cdr given) (source-file-hash f))
                  (refuse 'rename "save ~a first: verification reads it from disk, where it differs from the open document"
                    (source-file-path f)))
                (let ([t (read-disk-text (source-file-path f))])
                  (unless (and t (string=? (text-hash t) (source-file-hash f)))
                    (refuse-modified))))))
        (analysis-files a))
      (when (exists file-exists? (analysis-absent-files a))
        (refuse-modified))))

  (define (judge! plan vf v)
    (let ([file (verification-file-affected vf)] [before (verified-file-before v)] [after (verified-file-after v)]
          [outcome (canonical-comparison-outcome (verification-pair-comparison (verified-file-pair v)))]
          [text-of (lambda (path) (after-text plan path))])
      (for-each
        (lambda (a)
          (when (and a (not (eq? (analysis-status a) (run-status complete))))
            (refuse 'rename "renaming could not be verified: ~a" (or (analysis-failure a) "the analysis failed"))))
        (list before after))
      (cond
        [(canonical-difference? outcome)
         (let ([e (find (lambda (e) (in-reach? file e)) (errors-of after))]
               [refusal (canonical-difference-refusal outcome)])
           (cond
             [e (refuse 'rename "renaming would cause: ~a (~a)" (summary-error-message e) (error-place e text-of))]
             [refusal
              (refuse 'rename "renaming cannot be verified: ~a quotes a value whose equality cannot be established (~a~a)"
                (affected-path file) refusal (near plan (canonical-difference-position outcome)))]
             [else
              (refuse 'rename "renaming would change the expanded program of ~a~a"
                (affected-path file) (near plan (canonical-difference-position outcome)))]))]
        [(eq? outcome 'equal)
         (let ([e (exists (lambda (a) (find (lambda (e) (in-reach? file e)) (errors-of a))) (list before after))])
           (when e (refuse-error file e text-of)))]
        [else (refuse 'rename "renaming could not be verified: the comparison did not end")])))

  ;; Whether a library's run-time code quotes syntax is known only once it
  ;; is verified, so the verdict may ask for its importers' pairs next.
  (define (rename-verdict plan verified)
    (let* ([files (append (rename-plan-files plan) (rename-plan-syntax-files plan))]
           [file-of (lambda (v) (find (lambda (f) (string=? (affected-path (verification-file-affected f))
                                                            (verification-pair-path (verified-file-pair v))))
                                      files))])
      (for-each
        (lambda (f)
          (let ([file (verification-file-affected f)])
            (unless (affected-version file)
              (let ([t (read-disk-text (affected-path file))])
                (unless (and t (string=? (text-hash t) (text-hash (affected-text file))))
                  (refuse-modified))))))
        files)
      (for-each
        (lambda (v)
          (check-read-files! (verified-file-before v) (rename-plan-before-hashes plan))
          (check-read-files! (verified-file-after v) (rename-plan-after-hashes plan)))
        verified)
      (for-each (lambda (v) (judge! plan (file-of v) v)) verified)
      (let ([importers (rename-plan-syntax-importers plan)])
        (if (and (not (null? importers))
                 (not (exists (lambda (v) (memq (file-of v) (rename-plan-syntax-files plan))) verified))
                 (exists (lambda (v) (fx> (verified-file-phase0-syntax v) 0)) verified))
            (if (string? importers)
                (refuse 'rename "~a" importers)
                (begin
                  (for-each (lambda (f) (check-no-errors! (verification-file-affected f))) importers)
                  (verification-pairs plan importers)))
            '()))))

  (define (rename-edit plan capabilities encoding)
    (let ([edits-of (lambda (f)
                      (list->vector
                        (map (lambda (span)
                               (list (cons 'range (span->json-range (affected-text f) encoding (car span) (cdr span)))
                                     (cons 'newText (rename-plan-new-name plan))))
                             (affected-edits f))))]
          [files (filter (lambda (f) (pair? (affected-edits f))) (map verification-file-affected (rename-plan-files plan)))])
      (if (client-document-changes? capabilities)
          (list (cons 'documentChanges
                  (list->vector
                    (map (lambda (f)
                           (list (cons 'textDocument (list (cons 'uri (affected-uri f)) (cons 'version (or (affected-version f) 'null))))
                                 (cons 'edits (edits-of f))))
                         files))))
          (list (cons 'changes (map (lambda (f) (cons (string->symbol (affected-uri f)) (edits-of f))) files)))))))
