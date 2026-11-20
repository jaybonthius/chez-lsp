(library (rename-probes)
  (export run-rename-case)
  (import (chezscheme) (check) (hazards) (lsp-client) (programs) (analysis path)
          (only (analysis posix) exit-status-code exit-status-signal))

  (define fixtures (string-append (current-directory) "/tests/fixtures/rename"))

  (define (read-file path) (call-with-input-file path get-string-all))

  (define (files-under dir)
    (let walk ([rel ""])
      (apply append
        (map (lambda (name)
               (let ([r (if (string=? rel "") name (string-append rel "/" name))])
                 (if (file-directory? (string-append dir "/" r)) (walk r) (list r))))
             (list-sort string<? (directory-list (if (string=? rel "") dir (string-append dir "/" rel))))))))

  (define (token-delimiter? c) (or (char-whitespace? c) (memv c '(#\( #\) #\[ #\]))))

  (define (occurrences text name)
    (let ([n (string-length name)] [len (string-length text)])
      (let loop ([i 0] [acc '()])
        (cond
          [(> (+ i n) len) (reverse acc)]
          [(and (string=? (substring text i (+ i n)) name)
                (or (= i 0) (let ([c (string-ref text (- i 1))]) (or (token-delimiter? c) (memv c '(#\' #\` #\, #\@)))))
                (or (= (+ i n) len) (token-delimiter? (string-ref text (+ i n)))))
           (loop (+ i 1) (cons i acc))]
          [else (loop (+ i 1) acc)]))))

  (define (renamed text name new ks)
    (let ([at (map (lambda (k) (list-ref (occurrences text name) k)) ks)] [n (string-length name)])
      (let loop ([i 0] [at (list-sort < at)] [acc '()])
        (if (null? at)
            (apply string-append (reverse (cons (substring text i (string-length text)) acc)))
            (loop (+ (car at) n) (cdr at) (cons* new (substring text i (car at)) acc))))))

  (define (position-of text offset)
    (let loop ([i 0] [line 0] [column 0])
      (if (= i offset)
          (list (cons 'line line) (cons 'character column))
          (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1))))))

  (define (offset-of text p)
    (let loop ([i 0] [l 0])
      (if (= l (field p 'line)) (+ i (field p 'character)) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ l 1) l)))))

  (define (apply-edits text edits)
    (fold-left
      (lambda (text e)
        (let ([start (offset-of text (field e 'range 'start))] [end (offset-of text (field e 'range 'end))])
          (string-append (substring text 0 start) (field e 'newText) (substring text end (string-length text)))))
      text
      (list-sort (lambda (a b) (> (offset-of text (field a 'range 'start)) (offset-of text (field b 'range 'start))))
                 (vector->list edits))))

;; Indexing a fixture directory and verifying a rename across files can
  ;; take longer than a request usually waits.
  (define (slow-request c method params)
    (let ([id (send-request c method params)])
      (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (or (assq 'result m) (assq 'error m)))) 120)))

  (define (contains? needle haystack)
    (let ([n (string-length needle)])
      (let loop ([i 0])
        (and (<= (+ i n) (string-length haystack))
             (or (string=? needle (substring haystack i (+ i n))) (loop (+ i 1)))))))

  ;; A probe of verification passes only when verification refuses it: a
  ;; check of the plan that refuses first leaves the walk untested.
  (define (refusal-cause message)
    (cond
      [(exists (lambda (m) (contains? m message))
               '("renaming would change the expanded program" "renaming cannot be verified" "renaming would cause:"))
       'refused]
      [(contains? "is not resolved by the expander" message) 'refused-unresolved]
      [(contains? "is defined several times by one macro use" message) 'refused-defined-twice]
      [(contains? "no variable or macro here" message) 'refused-no-binding]
      [(contains? " includes" message) 'refused-included]
      [else #f]))

  (define (run-output root file)
    (let ([r (run-scheme (list (if (equal? (path-extension file) "sps") "--program" "--script") file) root 60)])
      (list (exit-status-code (program-status r)) (utf8->string (program-output r)) (utf8->string (program-error-output r)))))

  ;; A case renames the k-th whole-token occurrences of old in a fixture
  ;; file, as a rename at the first of them must. script? copies a program
  ;; under a .ss name, which makes it a script; others lists the other
  ;; files the rename edits and their occurrences; run names a file whose
  ;; output an accepted rename must leave unchanged. expected is accepted,
  ;; or the cause of the refusal, as refusal-cause names it.
  (define (run-rename-case name dir file old new ks expected script? others run)
    (let* ([target (if script? (string-append (path-root file) ".ss") file)]
           [entries (cons (cons ".chez-tools" "(root)\n(file-kind \"**/*.ss\" script)\n")
                          (map (lambda (f)
                                 (cons (if (and script? (string=? f file)) target f)
                                       (read-file (string-append fixtures "/" (if (string=? dir "") f (string-append dir "/" f))))))
                               ;; The probes at the top share it with the
                               ;; directories of the others, whose libraries
                               ;; would be ambiguous.
                               (if (string=? dir "")
                                   (filter (lambda (f) (not (file-directory? (string-append fixtures "/" f)))) (files-under fixtures))
                                   (files-under (string-append fixtures "/" dir)))))]
           [p (make-project (string-append "probe-" name) entries)]
           [c (start-server)])
      (dynamic-wind
        void
        (lambda ()
          (initialize! c '() (list (path->uri (project-root p))))
          (let* ([uri (path->uri (project-file p target))] [text (read-file (project-file p target))])
            (open-document! c uri 1 text)
            (slow-request c "chez-tools/sync" '())
            (let* ([r (slow-request c "textDocument/rename"
                        (list (cons 'textDocument (list (cons 'uri uri)))
                              (cons 'position (position-of text (list-ref (occurrences text old) (car ks))))
                              (cons 'newName new)))]
                   [refusal (and (eqv? (response-error-code r) -32803) (field r 'error 'message))])
              (if (eq? expected 'accepted)
                  (begin
                    (when refusal
                      (printf "~a: ~a -> ~a in ~a was refused: ~a\n" name old new target refusal)
                      (stop-server! c)
                      (display (client-stderr c)))
                    (check (not refusal))
                    (unless refusal
                      (let ([changes (field (response-result r) 'changes)]
                            [before (and run (run-output (project-root p) run))])
                        (for-each
                          (lambda (edited)
                            (let* ([path (project-file p (car edited))] [text (read-file path)] [entry (assq (string->symbol (path->uri path)) changes)])
                              (check-equal? (renamed text old new (cdr edited)) (if entry (apply-edits text (cdr entry)) text))))
                          (cons (cons target ks) others))
                        (for-each
                          (lambda (entry)
                            (let ([path (uri->path (symbol->string (car entry)))])
                              (write-project-file! p (path-relative-to path (project-root p)) (apply-edits (read-file path) (cdr entry)))))
                          changes)
                        (when run (check-equal? before (run-output (project-root p) run))))))
                  (let ([cause (and refusal (refusal-cause refusal))])
                    (unless (eq? cause expected)
                      (printf "~a: ~a -> ~a in ~a, expected ~a, was answered ~s\n" name old new target expected (or refusal r)))
                    (check-equal? expected cause))))))
        (lambda () (stop-server! c) (remove-project! p))))))
