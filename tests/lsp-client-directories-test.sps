(import (chezscheme) (check) (hazards) (languages) (lsp-client) (programs) (analysis path) (analysis posix))

(putenv "HOME" (format "/tmp/cz-offered-home-~a" (process-id)))
(putenv "XDG_CONFIG_HOME" (format "/tmp/cz-offered-home-~a/.config" (process-id)))

(define (far-library value) (format "(library (far) (export far) (import (chezscheme)) (define (far) ~a))\n" value))
(define importer "(import (chezscheme) (far))\n(far)\n")

(define (uri-of p name) (path->uri (project-file p name)))

(define (open! c p name)
  (open-document! c (uri-of p name) 1 (call-with-input-file (project-file p name) get-string-all)))

(define (messages c p name)
  (map (lambda (d) (field d 'message))
       (vector->list (field (car (last-pair (publications c (uri-of p name)))) 'diagnostics))))

(define definition-files
  (case-lambda
    [(c p name) (definition-files c p name 1)]
    [(c p name line)
     (let ([r (response-result
                (request c "textDocument/definition"
                  (list (list 'textDocument (cons 'uri (uri-of p name)))
                        (list 'position (cons 'line line) (cons 'character 1)))))])
       (if (vector? r) (map (lambda (l) (uri->path (field l 'uri))) (vector->list r)) r))]))

(define given '#())
(define given-to-languages '#())
(define asked '())

;; Stands in for a client that answers each request for its settings.
(define (answering c)
  (let ([answered '()])
    (lambda (m)
      (when (and (pair? m) (equal? (field m 'method) "workspace/configuration") (not (member (field m 'id) answered)))
        (set! answered (cons (field m 'id) answered))
        (set! asked (cons (uri->path (field (vector-ref (field m 'params 'items) 0) 'scopeUri)) asked))
        (respond-to! c (field m 'id)
          (vector (list (cons 'libraryDirectories given) (cons 'languageLibraryDirectories given-to-languages)))))
      #f)))

(define (sync-answering c)
  (let ([answer (answering-of c)] [id (send-request c "czlsp/sync" '())])
    (await-message c (lambda (m) (or (answer m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m)))))))

(define answerers (make-weak-eq-hashtable))
(define (answering-of c)
  (or (eq-hashtable-ref answerers c #f)
      (let ([answer (answering c)]) (eq-hashtable-set! answerers c answer) answer)))

(define (call-with-client files capable? run)
  (let ([far (make-project "lsp-client-far" (list (cons "far.sls" (far-library 1))))]
        [p (make-project "lsp-client-project" (cons (cons "main.sps" importer) files))]
        [c (start-server)])
    (set! given (vector (project-root far)))
    (set! given-to-languages '#())
    (set! asked '())
    (dynamic-wind
      void
      (lambda ()
        (initialize! c (if capable? '((workspace (configuration . #t))) '()))
        (open! c p "main.sps")
        (sync-answering c)
        (run c p far))
      (lambda () (stop-server! c) (remove-project! p) (remove-project! far)))))

(test "the client's directories for a project resolve its imports"
  (call-with-client '() #t
    (lambda (c p far)
      (check-equal? '() (messages c p "main.sps"))
      (check (member (project-root p) asked))
      (check-equal? (list (project-file far "far.sls")) (definition-files c p "main.sps")))))

(test "a client that cannot answer is not asked, and an unknown import is an error"
  (call-with-client '() #f
    (lambda (c p far)
      (check-equal? '() asked)
      (check-equal? 1 (length (messages c p "main.sps"))))))

(test "library-directories in .cz replaces the client's directories, and a .cz without it does not"
  (call-with-client (list (cons ".cz" "(root)\n(library-directories \"near\")\n") (cons "near/far.sls" (far-library 2))) #t
    (lambda (c p far)
      (check-equal? '() asked)
      (check-equal? (list (project-file p "near/far.sls")) (definition-files c p "main.sps"))))
  (call-with-client (list (cons ".cz" "(root)\n(exclude \"old/**\")\n")) #t
    (lambda (c p far) (check-equal? '() (messages c p "main.sps")))))

(test "the project's own library is found before the client's of the same name"
  (call-with-client (list (cons "src/far.sls" (far-library 2))) #t
    (lambda (c p far) (check-equal? (list (project-file p "src/far.sls")) (definition-files c p "main.sps")))))

(test "a change of the client's settings reaches open documents"
  (call-with-client '() #t
    (lambda (c p far)
      (set! given '#())
      (notify c "workspace/didChangeConfiguration" (list (cons 'settings '())))
      (sync-answering c)
      (check-equal? 1 (length (messages c p "main.sps"))))))

(test "the client is asked again when a source file is added, and not when one is saved"
  (call-with-client '() #t
    (lambda (c p far)
      (set! asked '())
      (write-project-file! p "main.sps" (string-append importer "(far)\n"))
      (notify c "textDocument/didSave" (list (list 'textDocument (cons 'uri (uri-of p "main.sps")))))
      (sync-answering c)
      (check-equal? '() asked)
      (write-project-file! p "new.sls" "(library (new) (export) (import (chezscheme)))\n")
      (notify c "textDocument/didSave" (list (list 'textDocument (cons 'uri (uri-of p "main.sps")))))
      (sync-answering c)
      (check (member (project-root p) asked)))))

(test "directories for files in a language are no part of what another file imports"
  (call-with-client (list (cons "script.ss" "#!noted\n(import (far))\n(far)\n")) #t
    (lambda (c p far)
      (let ([languages (make-project "lsp-client-languages" noted-language)])
        (set! given '#())
        (set! given-to-languages
          (vector (project-root far) (project-file languages "src") (chez-lang-source)))
        (notify c "workspace/didChangeConfiguration" (list (cons 'settings '())))
        (open! c p "script.ss")
        (sync-answering c)
        (check-equal? '() (messages c p "script.ss"))
        (check-equal? (list (project-file far "far.sls")) (definition-files c p "script.ss" 2))
        (check-equal? 1 (length (messages c p "main.sps")))
        (remove-project! languages)))))

(test-exit)
