(library (lsp protocol)
  (export
    ;; error codes and conditions
    lsp-error lsp-error-set lsp-error-code condition->lsp-error
    &request-failed make-request-failed request-failed?
    &content-modified make-content-modified content-modified?
    &request-cancelled make-request-cancelled request-cancelled?
    &invalid-params make-invalid-params invalid-params?
    ;; messages
    lsp-response lsp-error-response lsp-notification lsp-request
    ;; positions
    json->offset offset->json span->json-range json-range->span json-range->span/strict
    ;; capabilities
    client-capabilities? parse-client-capabilities client-position-encodings client-diagnostic-tags
    client-related-information? client-code-action-literals? client-document-changes?
    client-creates-files? client-link-support? client-hierarchical-symbols? client-markdown-hover?
    client-watch-registration? client-configuration? client-work-done-progress? client-prepare-rename? client-label-offset-support?
    negotiated-position-encoding server-capabilities
    ;; values
    json-ref json-check json-integer? diagnostic->json)
  (import (chezscheme) (lsp json) (analysis text) (analysis diagnostic))

  (define-condition-type &request-failed &error make-request-failed request-failed?)
  (define-condition-type &content-modified &error make-content-modified content-modified?)
  (define-condition-type &request-cancelled &error make-request-cancelled request-cancelled?)
  (define-condition-type &invalid-params &error make-invalid-params invalid-params?)

  (define-enumeration lsp-error
    (parse-error invalid-request method-not-found invalid-params internal-error
     server-not-initialized request-failed content-modified request-cancelled)
    lsp-error-set)

  (define (lsp-error-code e)
    (case e
      [(parse-error) -32700]
      [(invalid-request) -32600]
      [(method-not-found) -32601]
      [(invalid-params) -32602]
      [(internal-error) -32603]
      [(server-not-initialized) -32002]
      [(request-failed) -32803]
      [(content-modified) -32801]
      [(request-cancelled) -32800]
      [else (assertion-violationf 'lsp-error-code "~s is not an LSP error" e)]))

  (define (condition->lsp-error c)
    (cond
      [(request-failed? c) (lsp-error request-failed)]
      [(content-modified? c) (lsp-error content-modified)]
      [(request-cancelled? c) (lsp-error request-cancelled)]
      [(invalid-params? c) (lsp-error invalid-params)]
      [else (lsp-error internal-error)]))

  (define (lsp-response id result)
    (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'result result)))

  (define (lsp-error-response id e message)
    (list (cons 'jsonrpc "2.0") (cons 'id id)
          (cons 'error (list (cons 'code (lsp-error-code e)) (cons 'message message)))))

  (define (lsp-request id method params)
    (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'method method) (cons 'params params)))

  (define (lsp-notification method params)
    (list (cons 'jsonrpc "2.0") (cons 'method method) (cons 'params params)))

  (define (invalid-params who fmt . args)
    (raise (condition (make-invalid-params) (make-who-condition who)
             (make-message-condition (apply format fmt args)))))

  (define json-ref
    (case-lambda
      [(obj key)
       (unless (json-object? obj) (invalid-params 'json-ref "expected an object holding ~a" key))
       (cond
         [(assq key obj) => cdr]
         [else (invalid-params 'json-ref "missing ~a" key)])]
      [(obj key default)
       (unless (json-object? obj) (invalid-params 'json-ref "expected an object holding ~a" key))
       (cond
         [(assq key obj) => cdr]
         [else default])]))

  (define (json-check ok? x what)
    (unless (ok? x) (invalid-params 'json-check "expected ~a, not ~a" what (abbreviated x)))
    x)

  (define (abbreviated x)
    (let ([s (format "~s" x)])
      (if (fx> (string-length s) 60) (string-append (substring s 0 57) "...") s)))

  (define (json-integer? x) (and (integer? x) (exact? x)))

  (define (uinteger? x) (and (json-integer? x) (>= x 0)))

  (define (json-position-values json)
    (values (json-check uinteger? (json-ref json 'line) "a line number")
            (json-check uinteger? (json-ref json 'character) "a character number")))

  (define (json->offset t encoding json)
    (let-values ([(line character) (json-position-values json)])
      (text-position->offset t encoding line character)))

  (define (offset->json t encoding offset)
    (let-values ([(line character) (text-offset->position t encoding offset)])
      (list (cons 'line line) (cons 'character character))))

  (define (span->json-range t encoding start end)
    (list (cons 'start (offset->json t encoding start)) (cons 'end (offset->json t encoding end))))

  (define (json-range->span t encoding json)
    (let ([start (json->offset t encoding (json-ref json 'start))]
          [end (json->offset t encoding (json-ref json 'end))])
      (unless (<= start end) (invalid-params 'json-range->span "the range ends before it starts"))
      (values start end)))

  ;; A range a client sends with a change must lie in the text: clamping it,
  ;; as request positions are clamped, would hide that the client and the
  ;; server no longer hold the same text.
  (define (json-range->span/strict t encoding json)
    (let-values ([(start-line start-character) (json-position-values (json-ref json 'start))]
                 [(end-line end-character) (json-position-values (json-ref json 'end))])
      (let ([start (text-position->offset/strict t encoding start-line start-character)]
            [end (text-position->offset/strict t encoding end-line end-character)])
        (if (and start end (<= start end))
            (values start end)
            (values #f #f)))))

  (define-record-type client-capabilities
    (nongenerative) (sealed #t)
    (fields position-encodings diagnostic-tags related-information? code-action-literals? document-changes?
            creates-files? link-support? hierarchical-symbols? markdown-hover?
            watch-registration? configuration? work-done-progress? prepare-rename? label-offset-support?))

  ;; A capability of an unexpected shape counts as absent: a client's
  ;; quirk in a feature the server does not use must not stop it from
  ;; starting.
  (define (lenient-ref json . keys)
    (let loop ([json json] [keys keys])
      (cond
        [(null? keys) json]
        [(and (json-object? json) (assq (car keys) json)) => (lambda (m) (loop (cdr m) (cdr keys)))]
        [else #f])))

  (define (parse-client-capabilities json)
    (make-client-capabilities
      (let ([offered (lenient-ref json 'general 'positionEncodings)])
        (if (and (vector? offered) (for-all string? (vector->list offered)))
            (vector->list offered)
            '("utf-16")))
      (let ([tags (lenient-ref json 'textDocument 'publishDiagnostics 'tagSupport 'valueSet)])
        (if (vector? tags) (filter fixnum? (vector->list tags)) '()))
      (eq? #t (lenient-ref json 'textDocument 'publishDiagnostics 'relatedInformation))
      (json-object? (lenient-ref json 'textDocument 'codeAction 'codeActionLiteralSupport))
      (eq? #t (lenient-ref json 'workspace 'workspaceEdit 'documentChanges))
      (let ([operations (lenient-ref json 'workspace 'workspaceEdit 'resourceOperations)])
        (and (vector? operations) (member "create" (vector->list operations)) #t))
      (eq? #t (lenient-ref json 'textDocument 'definition 'linkSupport))
      (eq? #t (lenient-ref json 'textDocument 'documentSymbol 'hierarchicalDocumentSymbolSupport))
      (let ([formats (lenient-ref json 'textDocument 'hover 'contentFormat)])
        (and (vector? formats) (member "markdown" (vector->list formats)) #t))
      (eq? #t (lenient-ref json 'workspace 'didChangeWatchedFiles 'dynamicRegistration))
      (eq? #t (lenient-ref json 'workspace 'configuration))
      (eq? #t (lenient-ref json 'window 'workDoneProgress))
      (eq? #t (lenient-ref json 'textDocument 'rename 'prepareSupport))
      (eq? #t (lenient-ref json 'textDocument 'signatureHelp 'signatureInformation 'parameterInformation
                'labelOffsetSupport))))

  (define (negotiated-position-encoding capabilities)
    (if (member "utf-32" (client-capabilities-position-encodings capabilities))
        (position-encoding utf-32)
        (position-encoding utf-16)))

  (define (client-position-encodings capabilities)
    (client-capabilities-position-encodings capabilities))

  (define (client-diagnostic-tags capabilities)
    (client-capabilities-diagnostic-tags capabilities))

  (define (client-related-information? capabilities)
    (client-capabilities-related-information? capabilities))

  (define (client-code-action-literals? capabilities)
    (client-capabilities-code-action-literals? capabilities))

  (define (client-document-changes? capabilities)
    (client-capabilities-document-changes? capabilities))

  (define (client-creates-files? capabilities)
    (client-capabilities-creates-files? capabilities))

  (define (client-link-support? capabilities) (client-capabilities-link-support? capabilities))
  (define (client-hierarchical-symbols? capabilities) (client-capabilities-hierarchical-symbols? capabilities))
  (define (client-markdown-hover? capabilities) (client-capabilities-markdown-hover? capabilities))
  (define (client-configuration? capabilities) (client-capabilities-configuration? capabilities))
  (define (client-watch-registration? capabilities) (client-capabilities-watch-registration? capabilities))
  (define (client-work-done-progress? capabilities) (client-capabilities-work-done-progress? capabilities))
  (define (client-prepare-rename? capabilities) (client-capabilities-prepare-rename? capabilities))
  (define (client-label-offset-support? capabilities) (client-capabilities-label-offset-support? capabilities))

  ;; The specification allows options with kinds only for a client that
  ;; takes code action literals.
  (define (server-capabilities encoding capabilities)
    (list (cons 'positionEncoding (symbol->string encoding))
          (cons 'textDocumentSync (list (cons 'openClose #t) (cons 'change 2) (cons 'save (list (cons 'includeText #f)))))
          (cons 'documentSymbolProvider #t)
          (cons 'definitionProvider #t)
          (cons 'hoverProvider #t)
          (cons 'documentHighlightProvider #t)
          (cons 'completionProvider (list (cons 'triggerCharacters (vector)) (cons 'resolveProvider #f)))
          (cons 'signatureHelpProvider (list (cons 'triggerCharacters (vector " " "(")) (cons 'retriggerCharacters (vector))))
          (cons 'referencesProvider (list (cons 'workDoneProgress #t)))
          (cons 'workspaceSymbolProvider (list (cons 'workDoneProgress #t)))
          (cons 'renameProvider
            (append (if (client-prepare-rename? capabilities) (list (cons 'prepareProvider #t)) '())
                    (list (cons 'workDoneProgress #t))))
          (cons 'codeActionProvider
            (if (client-code-action-literals? capabilities)
                (list (cons 'codeActionKinds (vector "quickfix")))
                #t))
          (cons 'documentFormattingProvider #t)
          (cons 'documentRangeFormattingProvider #t)
          ;; No closer triggers it: indenting while typing reads only the
          ;; lines above, so it would move a list's first argument line that
          ;; formatting the whole file keeps where its author put it.
          (cons 'documentOnTypeFormattingProvider
            (list (cons 'firstTriggerCharacter "\n")))))

  (define (severity->json s)
    (case s [(error) 1] [(warning) 2] [(information) 3] [else 4]))

  (define (diagnostic-tag->json tag)
    (case tag [(unnecessary) 1] [else 2]))

  ;; A related path whose text cannot be read has no range to give, so its
  ;; related information is left out.
  (define (diagnostic->json d t encoding capabilities related-location)
    (let ([tags (filter (lambda (n) (memv n (client-diagnostic-tags capabilities)))
                        (map diagnostic-tag->json (enum-set->list (diagnostic-tags d))))]
          [related (if (client-related-information? capabilities)
                       (filter values
                         (map (lambda (r)
                                (let-values ([(uri text) (related-location (related-path r))])
                                  (and uri (fx<= (related-end r) (text-length text))
                                       (list (cons 'location
                                               (list (cons 'uri uri)
                                                     (cons 'range (span->json-range text encoding (related-start r) (related-end r)))))
                                             (cons 'message (related-message r))))))
                              (diagnostic-related d)))
                       '())])
      (append
        (list (cons 'range (span->json-range t encoding (diagnostic-start d) (diagnostic-end d)))
              (cons 'severity (severity->json (diagnostic-severity d)))
              (cons 'code (symbol->string (diagnostic-rule d)))
              (cons 'source "czlint")
              (cons 'message (diagnostic-message d)))
        (if (null? tags) '() (list (cons 'tags (list->vector tags))))
        (if (null? related) '() (list (cons 'relatedInformation (list->vector related))))))))
